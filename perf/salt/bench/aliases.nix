{path, checkMeta}:
let
  root = import ../outpaths.nix { inherit path checkMeta; };
  keep = builtins.fromJSON (builtins.readFile (builtins.getEnv "KEEP"));
  select = mask: value:
    if mask == {} then value else
    (builtins.mapAttrs (n: next: select next value.${n}) mask)
    // { recurseForDerivations = true; };
in select keep root
