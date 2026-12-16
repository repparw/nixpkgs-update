# Outpath evaluator experiment

The prototype runs the updater’s release expression with a Nix filter. It keeps the attribute names that nix-env accepts, uses builtins.tryEval on each value and checks the declared output names against the returned paths. The scratch harness records any remaining error. Do not consume a partial run.

## Reproduce

Use a fresh copy on Linux with systemd user scopes, GNU time at /run/current-system/sw/bin/time, Python 3, Git, Nix 2.35.6 and nix-eval-jobs 2.35.4 on PATH. Set NIXPKGS_CHECKOUT to a local Nixpkgs clone containing both commits below. From this directory run `bash reproduce.sh`. The script extracts a tracked source tree into a new directory and only changes the Salt file there. It uses a dummy Nix store, disables import from derivation and disallows builds. The full runs take several minutes each and use a two-CPU quota, a 12 GiB memory cap and no swap. The script omits the two unsuccessful attempts to evaluate the entire tree with one nix-env process.

The source snapshots are 990177a0839e0aabf3a3f28f71be2bdc8c4d3624 and 7cd98d60280a662ac98d0130c99fce38d04b3ecc. Their only difference is Salt 3008.5 to 3008.6. The expression comes from lines 33–96 of src/Outpaths.hs at NixOS/nixpkgs-update f13093b67123287498a19a0dff1798230efc6ea5. Those lines are identical at 375d2bae08773b3b8f816d3781a5bea478632b0f.

## Interpret the results

The sample selects 30 named attributes plus 470 package names chosen by sorting by-name entries by SHA-256. It exercises the real release mapping. Of 500 selected names, 495 produced rows. The timed region includes process startup, evaluation, collecting output and decoding it in Python. The harness checks exact normalized rows after timing. Six runs per configuration use all permutations of the three commands after warmup. The sample has a 3,500 MiB scope limit.

Full runs use a shared 10,300 MiB evaluator worker budget. The four nix-env ranges partition the top-level names at h, p and q. The alias check evaluates every group of identical output vectors spanning more than one range in a single extra invocation. This preserves the original leaf objects and tests whether nix-env suppresses duplicate names by identity. The tables report summed times for the four parts, excluding that separate check. Peak memory is the largest cgroup memory.peak across the parts. Full command times exclude the subsequent Python audit.

The default single-process nix-env evaluation hit the 12 GiB cgroup limit. A retry with GC_FREE_SPACE_DIVISOR=8, GC_MARKERS=2 and GC_MAXIMUM_HEAP_SIZE=10737418240 also ran out of memory. The four-part reference repeats initialization and changes how much work Nix can share. Its timing cannot establish a speedup over an unconstrained single process.

The diff compares each old attribute and its named output paths against the edited tree, then counts distinct package names after dropping the architecture. Branch selection follows the outpath rule in Update.hs. No updater, build, review or publication steps ran as part of this experiment. The benchmark uses the released evaluator, independent of the separate change proposed in nix-eval-jobs #491.

## Haskell check

Count.hs contains the updater's Outpaths.hs data types, parser and rebuild-count functions, plus the branch condition from Update.hs with its module qualifier removed. It takes two nix-env text outputs as arguments. With GHC, parsers, parsec, text, containers and vector available, run `ghc -O0 Count.hs -o count` and then `./count full/base-split/out full/edited-split/out`. To check the JSON conversion, run `python3 convert.py base-j2 edited-j2` followed by `./count full/base-j2/converted full/edited-j2/converted`.

The parser accepts a final empty record when the output ends with a newline. This produces 84,719 set entries from 84,718 actual attribute lines on each side of this experiment. The extra record cancels out in the difference. The attribute release-checks has no architecture suffix, so the parser assigns it an empty package name and takes release-checks as its architecture. Keep the same text format, newline handling and attribute mapping when comparing against an existing cache.

## Measurement notes

The files under evidence contain the sample runs, normalized output comparisons, local timings and peak-memory measurements. The parent two-worker run lost its exit status and timing file when the surrounding command was interrupted. Its captured JSON is used only for checking against an independent parent reference. The full timing comparison uses the edited revision, with one completed pass per configuration.

## Matching two active evaluators

For the additional comparison on the edited tree, run `bash fullrun parallel edited-parallel`, then `bash verify-nine edited` and `python3 audit.py edited-parallel edited-j2`. This uses xargs with two concurrent nix-env processes under one scope, nine disjoint top-level ranges, and GC_MARKERS=1. It concatenates all results before stopping the timer. The separate cross-range check took 7.60 seconds and retained all 1,356 names. Keep both the alias check and the final exact row comparison when changing the ranges.

Each configuration ran once on the full edited tree. Two nix-env processes finished in 139.75 seconds, used 260.56 CPU-seconds and peaked at 6.21 GiB. Two nix-eval-jobs workers took 159.21 seconds, used 308.54 CPU-seconds and peaked at 10.11 GiB. The range boundaries and order used information from the earlier runs on this tree. Changing both partitioning and GC settings confounds attribution. Replicate across unseen revisions and multiple runs with fixed partitions before drawing a throughput conclusion. No production worker fleet was simulated.
