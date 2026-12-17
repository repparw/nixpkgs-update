"""Run a command in the replay toolchain without a system Nix installation."""
import ctypes
import hashlib
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import urllib.request

# nixpkgs pkgsStatic.nix 2.35.6, cache.nixos.org/zvga0z3g1wlbiaqa12pl4s40y141g649.narinfo
URL = "https://cache.nixos.org/nar/14qxdkkr244kwyzj9bpaykl7cxzbf57gb0lw7xbkbfq2wlm72m87.nar.zst"
ARCHIVE = "8315f1bffd7639e319cc520652e013a9dacbb85e5ac19eff8224ce84dab35d15"
BINARY = "7726fe535c6dff03e30598ec7d41e7df3b10ac093d9f18414ff1074125de68cd"
BASE = "f13093b67123287498a19a0dff1798230efc6ea5"
LOCAL_BUILDS = {
    "haskell-generic-builder-test-wrapper.sh", "remove-references-to",
    "partial-order-0.2.0.0", "ghc-9.10.3-with-packages",
}


def verify(data, digest):
    if hashlib.sha256(data).hexdigest() != digest:
        raise SystemExit("Nix bootstrap checksum mismatch")


def install(nix):
    if nix.exists():
        verify(nix.read_bytes(), BINARY)
        return
    with urllib.request.urlopen(URL, timeout=45) as response:
        compressed = response.read(13504048)
    verify(compressed, ARCHIVE)
    if shutil.which("zstd"):
        nar = subprocess.check_output(["zstd", "-dc"], input=compressed)
    else:
        # Minimal Debian images often have the library without the CLI.
        try:
            zstd = ctypes.CDLL("libzstd.so.1")
        except OSError:
            raise SystemExit("Need zstd or libzstd.so.1")
        zstd.ZSTD_decompress.restype = ctypes.c_size_t
        zstd.ZSTD_decompress.argtypes = [ctypes.c_void_p, ctypes.c_size_t,
                                         ctypes.c_void_p, ctypes.c_size_t]
        buf = ctypes.create_string_buffer(43233592)
        if zstd.ZSTD_decompress(buf, len(buf), compressed, len(compressed)) != len(buf):
            raise SystemExit("Could not decompress Nix")
        nar = buf.raw
    # Extract only the pinned, statically linked ELF from this exact archive.
    start = nar.index(b"\x7fELF")
    binary = nar[start:start + 43205672]
    verify(binary, BINARY)
    nix.write_bytes(binary)
    nix.chmod(0o755)


def main():
    if len(sys.argv) < 3:
        raise SystemExit("usage: python3 perf/sandbox.py PRIVATE_DIR (--plan | COMMAND [ARGS...])")
    if (platform.system(), platform.machine()) != ("Linux", "x86_64"):
        raise SystemExit("This bootstrap requires x86_64 Linux")
    state = Path(sys.argv[1]).resolve()
    if not state.is_dir() or state.stat().st_uid != os.getuid() or state.stat().st_mode & 0o077:
        raise SystemExit("Use a private directory created with mktemp -d")
    os.chdir(Path(__file__).resolve().parents[1])
    for cmd in ("git", "bash", "tar", "awk", "sed", "grep", "timeout", "realpath"):
        if not shutil.which(cmd):
            raise SystemExit(f"Missing command: {cmd}")
    if subprocess.call(["git", "cat-file", "-e", BASE + "^{commit}"]):
        raise SystemExit(f"Missing benchmark baseline {BASE}. See perf/README.md")
    for directory in ("home", "bin", "tmp"):
        (state / directory).mkdir(exist_ok=True)
    nix = state / "bin/nix"
    install(nix)
    alias = state / "bin/nix-env"
    if not alias.exists():
        alias.symlink_to("nix")
    env = {k: v for k, v in os.environ.items() if not k.startswith(("NIX_", "XDG_"))}
    env.update(HOME=str(state / "home"), TMPDIR=str(state / "tmp"),
               PATH=f"{state}/bin:{env['PATH']}", NIX_CONF_DIR=str(state / "home"),
               NIX_CONFIG=f"""experimental-features = nix-command flakes
store = {state}/store
build-users-group =
max-jobs = 1
cores = 1
builders =
""")

    def run(*args, **kwargs):
        return subprocess.run([nix, *args], env=env, check=True, **kwargs)

    # Exercise namespace support before fetching Nixpkgs or GHC.
    run("shell", "--offline", "--expr", 'builtins.toFile "probe" "ok"',
        "-c", "nix-env", "--version", stdout=sys.stderr)
    compiler = ["-f", "perf/tools.nix", "compiler"]
    plan = run("build", "--no-link", "--dry-run", *compiler, stderr=subprocess.PIPE, text=True)
    for line in plan.stderr.splitlines():
        if line.startswith("  /nix/store/") and not line.endswith(".drv"):
            continue
        print(line, file=sys.stderr)
        drv = re.search(r"/nix/store/[a-z0-9]{32}-(.+)\.drv", line)
        if drv and drv[1] not in LOCAL_BUILDS:
            raise SystemExit("Unexpected source build. Check the binary cache.")
    if "will be fetched" in plan.stderr and shutil.disk_usage(state).free < 6 * 1024**3:
        raise SystemExit("Need 6 GiB free for a cold compiler install")
    if sys.argv[2] == "--plan":
        print("Compiler plan accepted.", file=sys.stderr)
        return
    os.execve(nix, ["nix", "shell", *compiler, "-c", *sys.argv[2:]], env)


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as error:
        sys.exit(error.stderr or error.returncode)
