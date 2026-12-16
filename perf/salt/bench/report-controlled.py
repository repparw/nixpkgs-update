"""Check the controlled eight-range runs before writing their measurements."""
import hashlib
import json
from pathlib import Path
from statistics import median

FULL = Path("full")
REFERENCE = "d56c9a1d9554465395b9ef81a39a45ee4bb73b1e8a665b9d1feece928c5463e0"


def parse(path):
    pairs = [line.split() for line in path.read_text().splitlines()]
    rows = dict(pairs)
    if len(rows) != len(pairs) or not rows:
        raise ValueError(f"missing or duplicate rows in {path}")
    return rows


def times(path):
    wall, user, system, _, code = path.read_text().split()
    if code != "0":
        raise ValueError(f"failed command in {path}")
    return {"wall_s": float(wall), "cpu_s": round(float(user) + float(system), 2)}


def collect(trial, jobs, reference):
    d = FULL / f"eight-{trial}-p{jobs}"
    if (d / "limits").read_text().splitlines() != ["200000 100000", "12884901888", "0"]:
        raise ValueError(f"resource limits changed in {d}")
    output = parse(d / "out")
    if output != reference:
        raise ValueError(f"output mismatch in {d}")
    parts = []
    merged = {}
    for i in range(8):
        folder = d / "parts"
        rows = parse(folder / f"{i}.out")
        if merged.keys() & rows.keys():
            raise ValueError(f"overlapping partitions in {d}")
        merged.update(rows)
        parts.append(dict(index=i, rows=len(rows), **times(folder / f"{i}.time")))
    aliases = parse(d / "joint")
    if not aliases.items() <= merged.items() or merged != output:
        raise ValueError(f"unexpected alias change in {d}")
    return dict(pair=trial, parallelism=jobs, **times(d / "time"),
                peak_GiB=int((d / "peak").read_text()) / 2**30, parts=parts,
                alias_query=dict(rows=len(aliases), **times(d / "joint.time")),
                mask_sha256=hashlib.sha256((d / "mask.json").read_bytes()).hexdigest())


def stats(vals):
    return {"median": median(vals), "min": min(vals), "max": max(vals)}


def main():
    reference = parse(FULL / "r1-unsplit/out")
    digest = hashlib.sha256(json.dumps(reference, sort_keys=True).encode()).hexdigest()
    if digest != REFERENCE:
        raise ValueError("wrong unsplit Salt reference")
    base = json.loads(Path("base-reference.json").read_text())
    packages = sorted({k.rpartition(".")[0] for k, v in base.items() if reference.get(k) != v})
    if len(packages) != 7 or any("nixosTests." in p for p in packages):
        raise ValueError("unexpected rebuild set")
    runs = [collect(i, j, reference) for i in range(1, 6)
            for j in ((1, 2) if i % 2 else (2, 1))]
    if len({r["mask_sha256"] for r in runs}) != 1:
        raise ValueError("alias groups changed")
    metrics = ("wall_s", "cpu_s", "peak_GiB")
    summary = {j: {key: stats([r[key] for r in runs if r["parallelism"] == j])
                   for key in metrics} for j in (1, 2)}
    pairs = {(r["pair"], r["parallelism"]): r for r in runs}
    change = {key: stats([100 * (pairs[i, 2][key] / pairs[i, 1][key] - 1)
                          for i in range(1, 6)]) for key in metrics}
    print(json.dumps(dict(sha256=digest, rows=len(reference),
                          paths=sum(v.count(";") + 1 for v in reference.values()),
                          rebuilds=packages, branch="master", summary=summary,
                          paired_change_percent=change, runs=runs), indent=2))


if __name__ == "__main__":
    main()
