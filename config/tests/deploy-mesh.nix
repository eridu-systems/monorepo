# What nixos/deploy and nixos/builder.nix read of the mesh, for their tests: ur, whose key is given, may log in from wherever it is.
{ key }:
{ lib, ... }:
{
  options.networking.wireguardMesh = {
    hosts = lib.mkOption { default.ur.address = "*"; };
    hostKeys = lib.mkOption {
      default.eridu = { };
      default.ur.mldsa44-ed25519 = key;
    };
  };
}
