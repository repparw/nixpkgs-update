# Updater performance tests

Run from the fork root on Linux with Nix, Git, Bash, GNU coreutils and Python 3. The baseline is the deployed source at `f13093b67123287498a19a0dff1798230efc6ea5`. A shallow checkout must contain that commit. Edit the candidate in the working tree and leave the baseline and test harness unchanged.

## Run in a sandbox without Nix or GHC

Use an x86_64 Linux sandbox with Python 3, Git, Bash, GNU command line tools, zstd or libzstd, and 6 GiB of free space. The sandbox must allow user and mount namespaces and HTTPS access to GitHub and cache.nixos.org. If a shallow clone lacks the baseline, fetch it from the fork with `git fetch --no-tags --depth=1 https://github.com/repparw/nixpkgs-update.git f13093b67123287498a19a0dff1798230efc6ea5`.

The first command after `mktemp` checks the pinned Nix binary, namespaces and compiler plan. It downloads Nix and the locked Nixpkgs source. The next command installs GHC and its dependencies in the same private directory. A cold plan on x86_64 listed another 702 MiB of downloads. Reuse the directory for subsequent commands in this sandbox.

```sh
set -e
state=$(mktemp -d)
python3 perf/sandbox.py "$state" --plan
python3 perf/sandbox.py "$state" ghc --version
python3 perf/sandbox.py "$state" bash perf/run.sh > runs.jsonl
python3 perf/summarize.py < runs.jsonl
```

Expect Nix 2.35.6, GHC 9.10.3 and 132 rows for the default replay. If setup fails, report the command and first error. The control file below can verify the summary code only. The private directory holds the entire toolchain and can be deleted after the run.

## Test a candidate

```sh
set -e
nix shell nixpkgs#python3 -c nix shell -f perf/tools.nix compiler -c bash perf/run.sh > runs.jsonl
nix shell nixpkgs#python3 -c python3 perf/summarize.py < runs.jsonl
```

The first run may fetch the compiler and dependencies. Both copies compile with the same optimization flags and look up external tools on PATH. The build script inserts one trace into temporary source copies to observe the selected branch without opening a PR. The replay uses a temporary Git repository, no Git credentials or remotes, and a dummy Nix store. It never passes `--pr`. Git and `nix-env` are real. Shell shims model metadata, update scripts, builds, tests and review. They record calls and outcomes without artificial delays.

Each side has its own revision cache. The runner alternates order, starts each case cold and measures five warm runs per side. A nonzero runner exit invalidates the comparison. The summary requires all paired runs. Wall and CPU times include the updater and subprocesses, excluding compilation and fixture setup. CPU includes reaped descendants. The times measure fixture overhead. They cannot predict throughput on a worker doing real builds.

For a quick check, append `--runs 1 --case both-fail --case build-failure` to the first command before redirecting output. The short run skips the summary. Use `--size 5000` to increase the number of synthetic jobs while keeping the same changed package counts.

The [control run](evidence/control.jsonl) compares two builds of the same source on Linux with GHC 9.10.3 and Nix 2.35.6. Run `python3 perf/summarize.py < perf/evidence/control.jsonl` to inspect the noise and expected call counts without Nix.

## What should fail

- The fixtures check exit status, rejection messages, two named outputs per job, full row digests across versions, package rebuild counts, branch selection, review policy and cache behavior. The digest comparison expects the current nix-env interface. A replacement evaluator needs an independent adapter that records the same normalized outputs.
- Python packages pass with 100 rebuilds and stop at 101. Ordinary updates go to master at 500 and staging at 501. A changed simple-vm job routes to staging-nixos.
- A failed build may skip the edited evaluation if it preserves the error. Moving the build above the evaluator unconditionally fails the double-failure case. It also builds packages previously rejected by the Python and zero-rebuild checks.
- For a performance claim, record the changed subprocess counts, median and range for each case. Check an unchanged candidate first. Reject changes that lose correctness or only benefit from a warmer cache. A full throughput claim needs representative real builds and review, measured under equal CPU and memory budgets.

## Check the workload

Run `python3 perf/classify.py /path/to/*worker*.stdout.log` on the six [public worker stdout files](https://nixpkgs-update-logs.nixos.org/~workers/) for one UTC day. December 15, 2026 had 2,100 complete jobs. Of 392 reaching edited evaluation, 189 failed the following build, 180 passed it and 23 hit the Python limit. The classifier counts a failed nix-build even when nix log subsequently fails. It excludes incomplete jobs and unpaired midnight fragments. Build success does not imply PR success.

The worker logs lack phase durations. Compare evaluation work avoided on build failures with extra builds on rejects using independently measured costs. Do not multiply total job duration by a stage count or treat the fixture mix as a production sample.

## Full evaluator replay

[Salt replay instructions](salt/bench/README.md) and [recorded measurements](salt/evidence/measurements.txt) are separate from the quick tests. Use an isolated copy and the documented limits. The [repeated full-tree measurements](salt/evidence/timings.json) cover five configurations on one edit. The unsplit runs required a higher memory limit. Repeat with independent revisions and error cases before changing evaluators.
