args:
let
  cfg = import ../../package.nix;
  job = import ../../job.nix;
  package = i:
    let
      name = if i == 0 then "demo" else "dep${toString i}";
      version = if i < cfg.changed then cfg.version else "fixed";
    in { inherit name; value = job "${name}-${version}"; };
in builtins.listToAttrs (builtins.genList package cfg.size)
