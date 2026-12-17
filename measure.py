"""Replay one recorded outpath pair with the update-batch CLI in isolated repositories."""
import gzip
import hashlib
from itertools import permutations
import json
from pathlib import Path
import resource
import subprocess
import sys
import tempfile
import time

from replay import fixture

ROOT = Path(__file__).resolve().parent
NAMES = ("upstream", "loop", "single")


def table(name, digest):
    with gzip.open(ROOT / "inputs" / (name + ".gz"), "rb") as f:
        data = f.read()
    assert hashlib.sha256(data).hexdigest() == digest and len(data.splitlines()) == 84718
    return data


def cpu():
    r = resource.getrusage(resource.RUSAGE_CHILDREN)
    return r.ru_utime + r.ru_stime


def run(binary, job, before, after):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        repo, env = fixture(root / "mock", job, 512)
        rev = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=repo, env=env, text=True).strip()
        cache = Path(env["CACHE_DIRECTORY"]) / "outpath" / rev
        cache.parent.mkdir(parents=True)
        cache.write_bytes(before)
        edited = root / "edited"
        edited.write_bytes(after)
        tool = repo.parent / "bin" / "nix-env"
        tool.unlink()
        tool.write_text("""#!/usr/bin/env bash
set -eu
grep -q '"2.0"' package.nix || exit 36
echo edited >> "$TRACE"
cat "$EDITED"
""")
        tool.chmod(0o755)
        trace = root / "trace"
        usage = root / "rss"
        command = ["time", "-q", "-f", "%M", "-o", str(usage), str(binary),
                   "update-batch", "--attrpath", "--outpaths", "--nixpkgs-review", "demo 1.0 2.0"]
        start_cpu, start = cpu(), time.monotonic()
        result = subprocess.run(command, cwd=repo, env=dict(env, TRACE=str(trace), EDITED=str(edited)),
                                capture_output=True, timeout=90)
        wall, proc = time.monotonic() - start, cpu() - start_cpu
        events = trace.read_text().splitlines()
        report = (result.stdout + result.stderr).decode().replace(tmp, "<tmp>")
        assert cache.read_bytes() == before and "baseline" not in events
        assert events.count("rewrite") == 1
        if job == "pass":
            assert result.returncode == 0 and "[bench] branch master" in report, report[-1000:]
            assert "\n7 package rebuild(s)" in report and "\n7 total rebuild path(s)" in report
            assert events.count("edited") == events.count("build") == events.count("review") == 1
        else:
            assert result.returncode == 1 and "The diff was empty after rewrites." in report, report[-1000:]
            assert not {"edited", "build", "review"}.intersection(events)
        return dict(wall_ms=round(wall*1000, 2), cpu_ms=round(proc*1000, 2),
                    maxrss_kib=int(usage.read_text())), (result.returncode, events, report)


def main():
    if len(sys.argv) != 4:
        raise SystemExit("Usage: python3 measure.py UPSTREAM LOOP SINGLE")
    bins = dict(zip(NAMES, map(Path.resolve, map(Path, sys.argv[1:]))))
    before = table("before", "58cea4a43d0fb64cf545d378fd840fc34fb438a5fbc8860a136c3e2517282bce")
    after = table("after", "639b03d5e4a3fda3a102982a3dc446da52b8d7845aba44a724eb5f7310505a3c")
    for job in ("noop", "pass"):
        ref = None
        for i, order in enumerate([NAMES, *permutations(NAMES)]):
            for name in order:
                metrics, outcome = run(bins[name], job, before, after)
                if ref is None:
                    ref = outcome
                assert ref == outcome, (job, name, i)
                print(json.dumps(dict(case=job, iteration=i, side=name, **metrics)), flush=True)


if __name__ == "__main__":
    main()
