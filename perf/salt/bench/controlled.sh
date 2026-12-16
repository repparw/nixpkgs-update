#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
unset GC_MARKERS GC_MAXIMUM_HEAP_SIZE GC_FREE_SPACE_DIVISOR EVAL_MEMORY_LIMIT EXPR KEEP LOW HIGH
export PYTHONNOUSERSITE=1
cmp tree/pkgs/by-name/sa/salt/package.nix 7cd98d60280a662ac98d0130c99fce38d04b3ecc.nix
test -s full/r1-unsplit/out
test -s base-reference.json
for trial in 1 2 3 4 5; do
  order=(1 2)
  if (( trial % 2 == 0 )); then order=(2 1); fi
  for jobs in "${order[@]}"; do
    name="eight-$trial-p$jobs"
    if [[ -e full/$name ]]; then echo "Refusing to reuse full/$name" >&2; exit 1; fi
    echo "START $name $(date -u +%T) $(uptime)"
    FANOUT=$jobs bash fullrun eight "$name"
    python3 - "$name" <<'PY'
from audit import read,compare
from pathlib import Path
import json,sys
name=sys.argv[1]
d=Path('full')/name
assert (d/'limits').read_text().splitlines()==['200000 100000','12884901888','0']
rows=read(name)
assert len(rows)==84718 and sum(v.count(';')+1 for v in rows.values())==141874
assert rows==read("r1-unsplit"), name
base=json.loads(Path('base-reference.json').read_text())
compare(base,rows)
packages={k.rpartition('.')[0] for k in base if base[k]!=rows.get(k)}
assert len(packages)==7 and not any('nixosTests.' in p for p in packages)
print('PASS',name,flush=True)
PY
  done
done

python3 report-controlled.py > controlled.json
