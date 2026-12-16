"""Validate every output map before exporting timings. Run in the bench directory."""
from pathlib import Path
import json, hashlib, sys
from audit import read, compare
from contextlib import redirect_stdout

expected = json.loads(Path("edited-reference.json").read_text())
base = json.loads(Path("base-reference.json").read_text())
if len(expected) != 84718 or sum(v.count(";")+1 for v in expected.values()) != 141874:
    raise ValueError("unexpected release set")
packages = sorted({k.rpartition(".")[0] for k in base if base[k] != expected.get(k)})
if len(packages) != 7 or any("nixosTests." in p for p in packages):
    raise ValueError("unexpected rebuild set")
for n in (1,2,3):
    for mode in ["unsplit","split","parallel","j1","j2"]:
        tag = "edited" if n == 1 and mode != "unsplit" else f"r{n}"
        name = f"{tag}-{mode}"
        with redirect_stdout(sys.stderr):
            rows = read(name)
            if mode in ("split","parallel"):
                prefix = tag if mode == "split" else name
                joint = read(prefix + "-aliases")
                if not joint.items() <= rows.items():
                    raise ValueError(f"alias evaluation diverged for {name}")
                clean = json.loads(Path(prefix + "-reference.json").read_text())
                if clean != rows:
                    raise ValueError(f"unexpected alias exclusions for {name}")
        if rows != expected:
            compare(expected, rows)
            raise ValueError(f"outpath mismatch: {name}")
        print(json.dumps(dict(run=name, rows=len(rows), paths=sum(v.count(";")+1 for v in rows.values()),
                              sha256=hashlib.sha256(json.dumps(rows,sort_keys=True).encode()).hexdigest(),
                              packages=packages, branch="master")))
