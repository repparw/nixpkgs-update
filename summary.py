"""Summarize complete, matching runs from measure.py."""
import json
import statistics
import sys
from itertools import permutations

names = ("upstream", "loop", "single")
expected = [(job, i, side) for job in ("noop", "pass")
            for i, order in enumerate([names, *permutations(names)]) for side in order]
records = [json.loads(line) for line in sys.stdin]
if [(r["case"], r["iteration"], r["side"]) for r in records] != expected:
    raise SystemExit("Missing, duplicate, or out-of-order measurements")
for job in ("noop", "pass"):
    for side in names:
        rows = [r for r in records if r["case"] == job and r["side"] == side and r["iteration"]]
        print(job, side, "median [min, max]")
        for key in ("wall_ms", "cpu_ms", "maxrss_kib"):
            v = [r[key] for r in rows]
            print(f"  {key}: {statistics.median(v):.2f} [{min(v)}, {max(v)}]")
