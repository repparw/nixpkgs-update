#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
base=f13093b67123287498a19a0dff1798230efc6ea5
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/base"
git archive "$base" | tar -xf - -C "$tmp/base"
bash perf/build.sh "$tmp/base" "$tmp/baseline" >&2
bash perf/build.sh . "$tmp/candidate" >&2
python3 perf/replay.py "$tmp/baseline" "$tmp/candidate" "$@"
