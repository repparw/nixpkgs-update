let
  lock = builtins.fromJSON (builtins.readFile ../flake.lock);
  src = builtins.fetchTree lock.nodes.nixpkgs.locked;
  pkgs = import src {
    config = {};
    overlays = [];
  };
  hp = pkgs.haskellPackages.override {
    overrides = _: prev: {
      partial-order = pkgs.haskell.lib.doJailbreak (pkgs.haskell.lib.markUnbroken prev.partial-order);
    };
  };
  pkg = hp.callPackage ../nixpkgs-update.nix { mkDerivation = attrs: attrs; };
  dependencies = builtins.filter (x: x != null) pkg.testHaskellDepends;
in {
  compiler = hp.ghcWithPackages (_: dependencies);
}
