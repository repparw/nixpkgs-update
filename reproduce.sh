#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
repo=$(realpath "${1:?provide a local nixpkgs-update clone}")
base=375d2bae08773b3b8f816d3781a5bea478632b0f
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export PYTHONDONTWRITEBYTECODE=1
for side in upstream loop single; do
  mkdir "$tmp/$side"
  git -C "$repo" archive "$base" | tar -xf - -C "$tmp/$side"
  if [[ $side != upstream ]]; then
    git -C "$tmp/$side" apply "$PWD/$side.patch"
  fi
  bash build.sh "$tmp/$side" "$tmp/$side-bin" >&2
done
ghc --make -dynamic -O1 -ioracle -outputdir "$tmp" oracle/Main.hs -o "$tmp/check" >&2
"$tmp/check" >&2
python3 measure.py "$tmp/upstream-bin" "$tmp/loop-bin" "$tmp/single-bin"
