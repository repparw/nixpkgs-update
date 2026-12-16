#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
if [[ -e tree || -e full || -e results.jsonl ]]; then
  echo "Run from a fresh unpacked directory to keep prior results." >&2
  exit 1
fi
command -v python3 >/dev/null
command -v nix-env >/dev/null
command -v nix-eval-jobs >../nej.path
nix-env --version
cat ../nej.path
bash prepare.sh
mkdir -p home
bash run python3 bench.py >results.jsonl
python3 report.py
bash fullrun 1 edited-j1
bash slices edited-split
bash verify-aliases edited
bash finish
