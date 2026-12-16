"""Summarize paired warm replays. Keep workload classes separate."""
import collections
import json
import statistics
import sys

from replay import CASES

groups = collections.defaultdict(dict)
for line in sys.stdin:
    row = json.loads(line)
    key = row["side"], row["case"]
    n = row["iteration"]
    if n in groups[key] or row["outcome"] != CASES[row["case"]][1]:
        raise SystemExit(f"invalid result {key} run {n}")
    groups[key][n] = row

if not groups:
    raise SystemExit("no results")
for case in CASES:
    a, b = (groups[side, case] for side in ("baseline", "candidate"))
    if len(a) < 6 or a.keys() != b.keys() or sorted(a) != list(range(len(a))):
        raise SystemExit(f"{case}: need cold + at least five paired warm runs")


def summary(values):
    return f"{statistics.median(values):.1f} [{min(values):.1f}, {max(values):.1f}]"


print("Warm runs only. Times in ms, median [min, max]. Calls are totals.")
print("case side n wall cpu edited build metadata")
for (side, case), runs in groups.items():
    warm = [r for i, r in runs.items() if i]
    print(case, side, len(warm),
          *(summary([r[k] for r in warm]) for k in ("wall_ms", "cpu_ms")),
          *(sum(r["events"].count(stage) for r in warm) for stage in ("edited", "build", "metadata")))
