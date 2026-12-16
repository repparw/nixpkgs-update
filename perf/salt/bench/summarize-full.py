"""Summarize the Salt replay after all full-tree comparisons have passed."""
import json
import sys
from decimal import Decimal
from pathlib import Path
from statistics import median

root = Path(sys.argv[1] if len(sys.argv) > 1 else "full")
methods = ("unsplit", "split", "parallel", "j1", "j2")


def measure(path):
    wall, user, system, _, status = (path / "time").read_text().split()
    if status != "0":
        raise ValueError(f"failed evaluation: {path}")
    peak = int((path / "peak").read_text())
    return Decimal(wall), Decimal(user) + Decimal(system), peak


def components(n, method):
    tag = "edited" if n == 1 and method != "unsplit" else f"r{n}"
    yield root / f"{tag}-{method}"
    if method == "split":
        yield root / f"{tag}-aliases"
    if method == "parallel":
        yield root / f"{tag}-parallel-aliases"


def collect(n, method):
    wall, cpu, peak = zip(*(measure(p) for p in components(n, method)))
    return dict(wall_s=float(sum(wall)), cpu_s=float(sum(cpu)),
                peak_GiB=max(peak) / 2**30)


def summarize(rows):
    result = {}
    for key in rows[0]:
        values = [row[key] for row in rows]
        result[key] = dict(median=median(values), low=min(values), high=max(values))
    return result


if __name__ == "__main__":
    results = {}
    for method in methods:
        runs = [collect(n, method) for n in (1, 2, 3)]
        results[method] = dict(runs=runs, summary=summarize(runs))
    print(json.dumps(results, indent=2))
