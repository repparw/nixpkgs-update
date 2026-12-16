{path, checkMeta}:
let
  tree = import ../outpaths.nix { inherit path checkMeta; };
  lo = builtins.getEnv "LOW";
  hi = builtins.getEnv "HIGH";
in builtins.removeAttrs tree
   (builtins.filter (n: n < lo || (hi != "" && n >= hi)) (builtins.attrNames tree))
