# Outpath evaluator experiment

The prototype runs the updater’s release expression with a Nix filter. It keeps the attribute names that nix-env accepts, uses builtins.tryEval on each value and checks the declared output names against the returned paths. The scratch harness records any remaining error. Do not consume a partial run.

The [controlled eight-range experiment](controlled.md) holds partitioning and garbage collection constant to measure the effect of running two queries at once.

## Salt 3008.5 to 3008.6

Median (min–max) of three edited-tree passes on the same revision. Both split timings include the extra alias query.

| Configuration | Elapsed (s) | CPU (s) | Peak (GiB) |
|---|---:|---:|---:|
| nix-env, unsplit | 186.48 (186.36–187.21) | 228.93 (228.48–230.69) | 19.07 (19.06–19.07) |
| nix-env, four sequential ranges | 232.61 (230.58–235.41) | 282.00 (279.73–285.64) | 7.31 (7.31–7.31) |
| nix-env, nine ranges with two processes | 147.35 (147.27–149.83) | 269.77 (269.75–272.08) | 6.21 (6.18–6.21) |
| nix-eval-jobs, one worker | 223.77 (218.19–227.91) | 225.39 (220.16–228.74) | 10.11 (10.09–10.35) |
| nix-eval-jobs, two workers | 156.14 (155.38–159.21) | 305.84 (303.81–308.54) | 10.11 (10.03–10.12) |

All 15 passes matched on 84,718 rows, 141,874 named output paths, seven rebuilds and master. The unsplit runs had a 24 GiB cap after failing at 12 GiB. The others had a 12 GiB cap. All runs used a two-CPU quota and no swap. Only the parallel split set GC_MARKERS=1.

[Per-run timings](../evidence/timings.json) · [Output digests and rebuilds](../evidence/parity.jsonl)

## Reproduce

Use a fresh copy on Linux with systemd user scopes, GNU time at /run/current-system/sw/bin/time, Python 3, Git, Nix 2.35.6 and nix-eval-jobs 2.35.4 on PATH. Set NIXPKGS_CHECKOUT to a local Nixpkgs clone containing both commits below. From this directory run `bash reproduce.sh`, followed by `bash repeat.sh` if you have enough RAM for a 24 GiB scope. The script extracts a tracked source tree into a new directory and only changes the Salt file there. It uses a dummy Nix store, disables import from derivation and disallows builds. Each full pass takes several minutes. All use a two-CPU quota and no swap. The unsplit command uses a 24 GiB cap. The other configurations use 12 GiB. The scripts omit the two unsuccessful attempts at 12 GiB.

The source snapshots are 990177a0839e0aabf3a3f28f71be2bdc8c4d3624 and 7cd98d60280a662ac98d0130c99fce38d04b3ecc. Their only difference is Salt 3008.5 to 3008.6. The expression comes from lines 33–96 of src/Outpaths.hs at NixOS/nixpkgs-update f13093b67123287498a19a0dff1798230efc6ea5. Those lines are identical at 375d2bae08773b3b8f816d3781a5bea478632b0f.

## Interpret the results

The sample selects 30 named attributes plus 470 package names chosen by sorting by-name entries by SHA-256. It exercises the real release mapping. Of 500 selected names, 495 produced rows. The timed region includes process startup, evaluation, collecting output and decoding it in Python. The harness checks exact normalized rows after timing. Six runs per configuration use all permutations of the three commands after warmup. The sample has a 3,500 MiB scope limit.

The full nix-eval-jobs runs use a shared 10,300 MiB worker budget. The four nix-env ranges partition the top-level names at h, p and q. The alias check evaluates every group of identical output vectors spanning more than one range in a single extra invocation. This preserves the original leaf objects and tests whether nix-env suppresses duplicate names by identity. The per-command time files separate the range evaluations from the alias check. The summary includes both. Peak memory is the largest cgroup memory.peak across the parts. Full command times exclude the subsequent Python audit.

The default single-process nix-env evaluation hit the 12 GiB cgroup limit. A retry with GC_FREE_SPACE_DIVISOR=8, GC_MARKERS=2 and GC_MAXIMUM_HEAP_SIZE=10737418240 also ran out of memory. The four-part reference repeats initialization and changes how much work Nix can share. Compare it with the successful one-process runs at 24 GiB.

The diff compares each old attribute and its named output paths against the edited tree, then counts distinct package names after dropping the architecture. Branch selection follows the outpath rule in Update.hs. No updater, build, review or publication steps ran as part of this experiment. The benchmark uses the released evaluator, independent of the separate change proposed in nix-eval-jobs #491.

## Haskell check

Count.hs contains the updater's Outpaths.hs data types, parser and rebuild-count functions, plus the branch condition from Update.hs with its module qualifier removed. It takes two nix-env text outputs as arguments. With GHC, parsers, parsec, text, containers and vector available, run `ghc -O0 Count.hs -o count` and then `./count full/base-split/out full/edited-split/out`. To check the JSON conversion, run `python3 convert.py base-j2 edited-j2` followed by `./count full/base-j2/converted full/edited-j2/converted`.

The parser accepts a final empty record when the output ends with a newline. This produces 84,719 set entries from 84,718 actual attribute lines on each side of this experiment. The extra record cancels out in the difference. The attribute release-checks has no architecture suffix, so the parser assigns it an empty package name and takes release-checks as its architecture. Keep the same text format, newline handling and attribute mapping when comparing against an existing cache.

## Repeated edited-tree measurements

The first four successful configurations ran in the order j1, split, j2, parallel. The first successful unsplit evaluation came later, after raising its memory ceiling. The two further passes use the order in [repeat.sh](repeat.sh). Run names beginning with `edited-` refer to the original pass. The other directories use `r1-`, `r2-` or `r3-`. The host was a Ryzen 5 5600X running other workloads. The limits apply to each configuration as a whole, including its child processes.

- `unsplit` runs the updater's original nix-env query in one process.
- `split` runs four ranges sequentially. The elapsed and CPU times sum the four processes and a separate alias check. The full-set query runs once per range with a different top-level filter.
- `parallel` runs nine ranges with two active processes and `GC_MARKERS=1`. Its elapsed time includes concatenating the results and the separate alias check. The boundaries and order were chosen using earlier measurements of this tree. This comparison changes partitioning, concurrency and garbage collection together.
- `j1` and `j2` use one and two nix-eval-jobs workers respectively.

The reported values are the median and min–max of three passes on one edit. The alias checks re-evaluate 1,221 rows for the sequential split and 1,356 for the parallel split. Times exclude Python verification, including preparation of the alias lists. Each peak is the highest memory.peak in any scope used by that run. Read the raw inputs with `python3 summarize-full.py ../evidence` and compare them to [timings.json](../evidence/timings.json). [parity.jsonl](../evidence/parity.jsonl) contains each normalized digest and the rebuild set against the same parent reference.

The original [measurements.txt](../evidence/measurements.txt) records the exploratory pass, with alias costs on separate lines. A parent two-worker run lost its exit status when interrupted. Its captured JSON was only used to cross-check an independent four-range parent reference. A separate unsplit pass lost its timer, so it was rerun. Its output was byte-identical to the first two completed unsplit passes. Neither interrupted run contributes timing data. These runs measure the evaluator on a single update. They do not establish aggregate worker throughput or generalize to unseen revisions.
