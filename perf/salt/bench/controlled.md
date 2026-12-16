# Does concurrency help with the same eight nix-env ranges?

This comparison changes how many range queries can run at once. It uses the edited Salt tree from the [evaluator replay](README.md). Both sides run the same eight queries in the same launch order. The serial side runs them one at a time. The parallel side starts the next query as soon as one of two slots becomes free.

## Results

Median (min–max) of five runs per configuration. The final column summarizes the percentage change calculated within each pair. It can differ from the change between the two column medians.

| Metric | One at a time | Two at a time | Paired change |
|---|---:|---:|---:|
| Elapsed time (s) | 273.03 (259.11–280.84) | 147.00 (137.74–150.93) | -46.5% (-47.6% to -45.2%) |
| CPU time (s) | 270.87 (257.06–278.37) | 281.55 (263.67–289.79) | +3.3% (+1.2% to +5.9%) |
| Peak RAM (GiB) | 5.70 (5.68–5.70) | 9.76 (9.75–9.78) | +71.3% (+71.0% to +71.6%) |

All ten results matched the unsplit reference on 84,718 rows, 141,874 named output paths, seven rebuilds and the master branch. Every run rechecked the same 1,354 rows for aliases. No rows were discarded. The alias query and reconciliation are included in the timings.

[Per-run measurements, individual ranges and reference digest](../evidence/controlled.json)

| Pair | Execution order | Elapsed (s), 1 → 2 | CPU (s), 1 → 2 | Peak (GiB), 1 → 2 |
|---|---|---:|---:|---:|
| 1 | 1 then 2 | 259.11 → 138.71 | 257.06 → 265.67 | 5.70 → 9.75 |
| 2 | 2 then 1 | 262.99 → 137.74 | 260.65 → 263.67 | 5.70 → 9.78 |
| 3 | 1 then 2 | 280.84 → 150.93 | 278.37 → 289.79 | 5.69 → 9.75 |
| 4 | 2 then 1 | 279.12 → 147.00 | 276.92 → 281.55 | 5.70 → 9.76 |
| 5 | 1 then 2 | 273.03 → 149.67 | 270.87 → 286.94 | 5.68 → 9.76 |

The result measures the cost of changing concurrency on fixed partitions. The updater normally runs an unsplit query. This test cannot determine whether multiple updater workers on a shared host would complete more updates per hour.

## Protocol

1. Start with the prepared tree, original unsplit output and parent reference from `bash reproduce.sh` and `bash repeat.sh`. These prerequisites include a 24 GiB unsplit run. The controlled runs themselves each have a 12 GiB limit for the entire process group.
2. From this directory, run `bash controlled.sh`. The runner refuses to reuse an output directory. Keep Python assertions enabled. Five pairs run in alternating order, starting with serial. The machine has two CPUs worth of quota and no swap for each evaluation scope. No builds run.
3. Run `python3 report-controlled.py` to regenerate the JSON report from the captured data. It checks the exit codes, scope limits, normalized output map, disjoint ranges and alias checks. The script verifies the SHA-256 digest of the unsplit reference before comparing the edited outputs. It uses the same parent reference to check rebuilds and the branch rule.

Each original range gets one extra boundary. The seven boundaries are `d`, `h`, `k`, `p`, `python`, `q` and `tests`. Ranges are half-open on the top-level name. Numbering from zero, both commands submit ranges in order 7, 3, 2, 6, 4, 0, 1, 5. Both use `GC_MARKERS=1`, the same dummy store and the same name filters. The boundaries and order were chosen using earlier results on this tree. No parameters changed based on these ten runs.

The timer includes the launcher, all eight queries, concatenation, generation of an alias mask, the joint alias query and writing the reconciled result. It excludes the independent comparison with the reference. Peak memory is cgroup v2 `memory.peak` for the entire timed process group. Unlike the original exploratory measurements, this timing includes Python alias preparation and reconciliation. Use the paired results to estimate the effect of changing concurrency. Avoid attributing differences from the earlier four- and nine-range runs to any single factor.

Pair 1 used nice 18. A timer exited during the next parallel pass. That output matched the first parallel run byte for byte, but the pass had no timing and was excluded. The replacement and all remaining pairs ran under a temporary systemd service at effective nice 19. The priority was identical within each pair. The Ryzen 5 5600X host also ran unrelated workloads. Results cover one edit and one updater evaluation at a time.
