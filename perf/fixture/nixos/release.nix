args:
let
  cfg = import ../package.nix;
  job = import ../job.nix;
in {
  tests.simple-vm = job (if cfg.vm then "vm-${cfg.version}" else "vm");
  tests.simple-container = job "container";
}
