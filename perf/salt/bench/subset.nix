{ path, checkMeta }@args:
let
  tree = import ../outpaths.nix args;
  selected = builtins.fromJSON (builtins.readFile ./names.json);
in
  builtins.intersectAttrs (builtins.listToAttrs (map (name: { inherit name; value = true; }) selected)) tree
