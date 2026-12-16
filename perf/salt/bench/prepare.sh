set -euo pipefail
repo="${NIXPKGS_CHECKOUT:?Set NIXPKGS_CHECKOUT to a local Nixpkgs checkout}"
before=990177a0839e0aabf3a3f28f71be2bdc8c4d3624
after=7cd98d60280a662ac98d0130c99fce38d04b3ecc
mkdir tree
git -C "$repo" archive "$before" | tar -x -C tree
git -C "$repo" diff --name-only "$before" "$after"
for v in "$before" "$after"; do git -C "$repo" show "$v:pkgs/by-name/sa/salt/package.nix" > "$v.nix"; done
