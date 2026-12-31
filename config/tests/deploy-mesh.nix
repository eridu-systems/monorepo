# What nixos/deploy and nixos/builder.nix read of the mesh, for their tests: eridu and ur, whose key is given, may log in from wherever they are.
{ key }:
{ lib, ... }:
{
  options.networking.wireguardMesh = {
    hosts = lib.mkOption {
      default.eridu.address = "*";
      default.ur.address = "*";
    };
    hostKey = lib.mkOption {
      default.eridu = key;
      default.ur = key;
    };
  };
}
