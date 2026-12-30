# The uids that the machine gave (/var/lib/nixos/uid-map), for the slices that logind names by them.
{ config, lib, ... }:
{
  options.eridu.uids = lib.mkOption {
    type = lib.types.attrsOf lib.types.int;
    default = { };
  };
  config.users.users = lib.mapAttrs (_: uid: { inherit uid; }) config.eridu.uids;
}
