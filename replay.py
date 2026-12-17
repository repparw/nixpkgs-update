"""Run actual update-batch against a temporary Git repo with synthetic Nix jobs."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import tempfile
import time

HERE = Path(__file__).resolve().parent
# Number of changed ordinary jobs, expected branch or diagnostic.
CASES = {
    "pass": (1, "master"),
    "build-failure": (1, "nix build failed."),
    "noop": (1, "The diff was empty after rewrites."),
    "zero": (0, "Update edits cause no rebuilds."),
    "python100": (100, "master"),
    "python101": (101, "Python package with too many package rebuilds 101"),
    "limit500": (500, "master"),
    "limit501": (501, "staging"),
    "vm": (1, "staging-nixos"),
    "eval-failure": (1, "Received ExitFailure 9"),
    "both-fail": (1, "Received ExitFailure 9"),
}


def fixture(root, case, size):
    repo = root / "repo"
    shutil.copytree(HERE / "fixture", repo)
    for folder in ["bin", "logs", "output"]:
        (root / folder).mkdir()
    for tool in ["nix", "nix-env", "nix-shell", "nix-build", "nixpkgs-review", "gist", "tree"]:
        (root / "bin" / tool).symlink_to(HERE / "shim")
    env = dict(PATH=f"{root}/bin:{os.environ['PATH']}", HOME=str(root), LC_ALL="C.UTF-8",
               XDG_CACHE_HOME=str(root / "cache"), XDG_CONFIG_HOME=str(root / "config"),
               CACHE_DIRECTORY=str(root / "data"), LOGS_DIRECTORY=str(root / "logs"),
               GIT_CONFIG_NOSYSTEM="1", GIT_ALLOW_PROTOCOL="file",
               GIT_AUTHOR_DATE="2001-01-02T12:00:00Z", GIT_COMMITTER_DATE="2001-01-02T12:00:00Z",
               REAL_ENV=shutil.which("nix-env"), NIX_REMOTE="dummy://", CASE=case,
               NIX_CONFIG="substituters =\nmax-jobs = 0\nallow-import-from-derivation = false")
    count = CASES[case][0]
    python = "# buildPythonPackage" if case.startswith("python") else ""
    vm = str(case == "vm").lower()
    (repo / "package.nix").write_text(
        f'{{ version = "1.0"; size = {size}; changed = {count}; vm = {vm}; }} {python}\n')

    def git(*args):
        subprocess.run(["git", *args], cwd=repo, env=env, check=True)

    git("init", "-qb", "master")
    git("config", "user.name", "fixture")
    git("config", "user.email", "fixture@example.invalid")
    git("add", ".")
    git("commit", "-qm", "fixture")
    (root / "cache").mkdir(exist_ok=True)
    (root / "cache" / "nixpkgs").symlink_to(repo)
    (repo / ".git/FETCH_HEAD").touch()
    for branch in ["master", "staging", "staging-next", "staging-nixos"]:
        git("update-ref", f"refs/remotes/upstream/{branch}", "HEAD")
    return repo, env


def cpu():
    r = resource.getrusage(resource.RUSAGE_CHILDREN)
    return r.ru_utime + r.ru_stime


def run(binary, case, repo, env, iteration, side, size):
    trace = repo.parent / f"trace-{iteration}"
    cmd = [binary, "update-batch", "--attrpath", "--outpaths", "--nixpkgs-review", "demo 1.0 2.0"]
    start_cpu, start = cpu(), time.monotonic()
    result = subprocess.run(cmd, cwd=repo, env=dict(env, TRACE=str(trace)),
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=60)
    wall_ms, cpu_ms = (time.monotonic() - start) * 1000, (cpu() - start_cpu) * 1000
    log = result.stdout
    if "Failed to fetch." in log:
        raise SystemExit("Unexpected fetch in isolated fixture")
    events = trace.read_text().splitlines() if trace.exists() else []

    def check(ok, msg):
        if not ok:
            raise SystemExit(f"{side} {case}: {msg}\n{events}\n{log[-2400:]}")

    count, expected = CASES[case]
    success = expected in ("master", "staging", "staging-nixos")
    check(result.returncode == (0 if success else 1), "wrong exit status")
    if success:
        check(f"[bench] branch {expected}\n" in log, "wrong branch")
        check(f"\n{count + (case == 'vm')} package rebuild(s)" in log, "wrong rebuild count")
        check(events.count("build") == 1, "target build count")
        check(events.count("review") == int(expected != "staging"), "review policy")
    else:
        check(expected in log and "[bench] branch" not in log, "wrong rejection")
        check("review" not in events, "review after failure")
    if case in ("zero", "python101"):
        check("build" not in events, "new build on previously rejected job")
    if case == "noop":
        check("edited" not in events and "build" not in events, "work after no-op")
    if case == "build-failure":
        check(events.count("build") == 1 and "fixture failure" in log, "missing build failure")
    check(events.count("rewrite") == 1, "rewrite count")
    check(events.count("baseline") <= int(iteration == 0), "unexpected baseline evaluation")
    digest = {}
    for phase in ("baseline", "edited"):
        path = trace.with_suffix("." + phase)
        if path.exists():
            rows = sorted(path.read_bytes().splitlines())
            check(len(rows) == size + 2 and all(b"doc=" in row and b"/nix/store/" in row for row in rows), "wrong output coverage")
            digest[phase] = hashlib.sha256(b"\n".join(rows)).hexdigest()
    if success:
        check("edited" in digest, "no edited output paths captured")
    return dict(case=case, side=side, iteration=iteration, cache="cold" if not iteration else "warm",
                wall_ms=round(wall_ms, 2), cpu_ms=round(cpu_ms, 2), events=events, paths=digest,
                outcome=expected, status=result.returncode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("candidate", type=Path, nargs="?")
    parser.add_argument("--runs", type=int, default=5, help="warm repetitions after cold start")
    parser.add_argument("--size", type=int, default=512)
    parser.add_argument("--case", choices=CASES, action="append")
    args = parser.parse_args()
    if args.size < 501 or args.runs < 1 or not shutil.which("nix-env"):
        parser.error("need size >= 501, runs >= 1 and nix-env on PATH")
    binaries = {"baseline": args.baseline.resolve()}
    if args.candidate:
        binaries["candidate"] = args.candidate.resolve()
    for case in args.case or CASES:
        with tempfile.TemporaryDirectory() as tmp:
            fixtures = {s: fixture(Path(tmp) / s, case, args.size) for s in binaries}
            for iteration in range(args.runs + 1):
                rows = {}
                for side in list(binaries)[::(-1 if iteration % 2 else 1)]:
                    row = run(binaries[side], case, *fixtures[side], iteration, side, args.size)
                    rows[side] = row
                    print(json.dumps(row), flush=True)
                if args.candidate:
                    a, b = rows["baseline"]["paths"], rows["candidate"]["paths"]
                    if a != b and not (case == "build-failure" and b == {k:v for k,v in a.items() if k != "edited"}):
                        raise SystemExit(f"{case}: output mismatch {a} != {b}")


if __name__ == "__main__":
    main()
