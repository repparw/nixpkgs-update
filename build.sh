#!/usr/bin/env bash
# Compile a disposable copy. Expose the branch before the GitHub boundary.
set -euo pipefail
src=$(realpath "$1")
out=$(realpath -m "$2")
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp -R "$src"/{app,src,nixpkgs-update.cabal} "$tmp/"
cd "$tmp"
chmod -R u+w .
unset GIT NIX NIXPKGSREVIEW TREE GIST TIMEOUT
sed -i '/^publishPackage log .* = do$/a\  liftIO $ putStrLn ("[bench] branch " <> T.unpack prBase)' src/Update.hs
grep -qF '[bench] branch' src/Update.hs
mapfile -t extensions < <(awk '/^  default-extensions:/{e=1;next} /^  ghc-options:/{exit} e{print "-X"$1}' nixpkgs-update.cabal)
ghc --make -j1 -dynamic -O2 -flate-specialise -fspecialise-aggressively \
  -XHaskell2010 "${extensions[@]}" -fplugin=Polysemy.Plugin -isrc -iapp app/Main.hs -o "$out"
