"""Recheck potential aliases in one graph without changing the original leaf values."""
from collections import defaultdict
import json
import os
from pathlib import Path
import subprocess
import sys

root = Path(os.environ["RESDIR"])
groups = defaultdict(list)
rows = {}
for i in range(8):
    for line in (root / "parts" / f"{i}.out").read_text().splitlines():
        name, paths = line.split()
        if name in rows:
            raise ValueError(f"duplicate key {name}")
        rows[name] = paths
        groups[paths].append((i, name))

keep = {}
names = set()
for group in groups.values():
    if len({i for i, _ in group}) > 1:
        for _, name in group:
            names.add(name)
            obj = keep
            for component in name.split("."):
                obj = obj.setdefault(component, {})
mask = root / "mask.json"
mask.write_text(json.dumps(keep, sort_keys=True))
if not names:
    raise ValueError("expected cross-range aliases on this fixture")
with (root / "joint").open("w") as f:
    subprocess.run(["/run/current-system/sw/bin/time", "-f", "%e %U %S %M %x",
                    "-o", str(root / "joint.time"), "nix-env", "-f", "aliases.nix",
                    "-qaP", "--no-name", "--out-path", "--arg", "path", str(Path.cwd() / "tree"),
                    "--arg", "checkMeta", "true", "--show-trace"],
                   env=dict(os.environ, KEEP=str(mask)), stdout=f, check=True)
seen = set()
for line in (root / "joint").read_text().splitlines():
    name, paths = line.split()
    if name not in names or name in seen or rows[name] != paths:
        raise ValueError(f"alias mismatch {name}")
    seen.add(name)
discard = names - seen
print(f"checked {len(names)} rows, discarded {len(discard)}", file=sys.stderr)
with (root / "combined").open() as combined:
    for line in combined:
        if line.split()[0] not in discard:
            sys.stdout.write(line)
