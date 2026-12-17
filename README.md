# Replaying cached nixpkgs-update outpaths

This benchmark runs `update-batch` with a warm revision cache and recorded `nix-env` output from a Salt update. It measures local updater time. Evaluation, builds, tests, and review are simulated, so these timings cannot establish production throughput.

![Upstream and the Text parser on 84,718 cached rows. Median no-op time fell from 3.234 to 0.297 seconds. With a version change it fell from 10.060 to 0.754 seconds.](benchmark.png)

## Inspect the measurements

See the [raw runs](runs.jsonl) and [summary](summary.txt). Run `python3 summary.py < runs.jsonl` to check the run order and print medians and ranges. Iteration zero warms each binary. The six measured rounds cover all six orders of the three implementations. The PNG shows upstream and the proposed single parser. The raw data also includes the implementation from the fork.

| Label | Source |
| --- | --- |
| upstream | [NixOS/nixpkgs-update at 375d2ba](https://github.com/NixOS/nixpkgs-update/tree/375d2bae08773b3b8f816d3781a5bea478632b0f) |
| loop | Same base with the parser, tests and Cabal registration from [fork PR 2 at a3a7e27](https://github.com/repparw/nixpkgs-update/commit/a3a7e27cb8d06702e2c2b44eb6dfba77b867b93f), including the locale fix |
| single | Same base with [single.patch](single.patch), the [proposed change](https://github.com/repparw/nixpkgs-update/commit/2922e16e8bf12693450a56ba9e657cca3f11d322). It reads cached text in the process locale and only splits rows when the updater needs the set. It compares the complete output column. |

## Repeat the comparison

Get the harness with `git clone --depth 1 --branch bench/outpath-parser https://github.com/repparw/nixpkgs-update.git outpath-replay`. Run the commands below from `outpath-replay`.

Use Linux with Nix, Git, Python 3, Bash, GNU time, tar and coreutils. Supply a separate local clone of NixOS/nixpkgs-update containing the upstream commit listed above. The script extracts temporary copies and leaves the clone untouched. The first invocation may download the compiler and dependencies from the Nix binary cache.

```sh
set -e
repo=/absolute/path/to/nixpkgs-update
nix shell -f tools.nix compiler -c bash reproduce.sh "$repo" > fresh.jsonl
python3 summary.py < fresh.jsonl
```

For the same limits on a systemd host, prefix the nix shell command with `systemd-run --user --scope -q -p MemoryMax=3G -p MemorySwapMax=0 -p CPUQuota=170% nice -n 18 ionice -c 3`. The recorded runs used GHC 9.10.3 on an AMD Ryzen 5 5600X. Builds run outside the timed region. To redraw the chart, run `node chart.cjs fresh.jsonl | rsvg-convert -o fresh.png` with Node.js, librsvg and Liberation Sans available.

The comparison in oracle/ exercises the two parser definitions in isolation. It converts each original output vector back to text, preserving output names and separators, and checks the complete sets. It tries all 177,156 strings up to length five over an 11-character alphabet and additional whitespace cases. These checks are finite.

## What ran

The two input files are compressed nix-env output from the [Salt 3008.5 to 3008.6 experiment](https://github.com/repparw/nixpkgs-update/tree/2444312d04e650aad5bbcfd9444fd9edab56607f/perf/salt/bench). Each contains 84,718 rows. measure.py verifies the hashes before running. Neither full evaluation runs again.

Every run starts with the same cached table. In the no-op case a simulated update script leaves the repository untouched. In the changed case a simulated version edit triggers the updater to read the second recorded table. External metadata lookups, builds, tests, and review are simulated. The replay uses temporary repositories without remotes and omits the publication flag. The harness adds a branch trace to disposable source copies and requires identical exit status, normalized output and subprocess events. The changed case must report seven rebuilds and select master. Both cases must preserve the cache.

Wall time includes program startup and child processes. CPU time covers reaped children. Peak RSS is GNU time's maximum resident set size for each invocation. The table shows the median of those peaks. Source fixtures and compiler setup are adapted from [the fork's replay harness](https://github.com/repparw/nixpkgs-update/tree/2444312d04e650aad5bbcfd9444fd9edab56607f/perf).
