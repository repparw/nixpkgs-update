#!/usr/bin/env bash
# Run after reproduce.sh in a fresh checkout. The unsplit run needs 24 GiB.
set -euo pipefail
cd "$(dirname "$0")"
cmp tree/pkgs/by-name/sa/salt/package.nix 7cd98d60280a662ac98d0130c99fce38d04b3ecc.nix
unset EVAL_MEMORY_LIMIT GC_MARKERS GC_MAXIMUM_HEAP_SIZE GC_FREE_SPACE_DIVISOR
bash fullrun parallel edited-parallel
bash verify-nine edited
bash repeat-evals r1:unsplit \
  r2:parallel r2:j2 r2:split r2:j1 r2:unsplit \
  r3:j2 r3:j1 r3:split r3:parallel r3:unsplit
python3 verify-reruns.py > parity.jsonl
python3 summarize-full.py > timings.json
