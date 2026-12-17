name: { x86_64-linux = derivation {
  inherit name;
  system = "x86_64-linux";
  builder = "/none";
  outputs = [ "out" "doc" ];
}; }
