# What no public commit may have, from the input `private`, as src/Leaks.hs reads it: kinds of things, and what there is of each. Words count only whole.
{ lib, private }:
let
  inherit (private) identities mesh;
  hosts = lib.attrValues mesh.hosts;
  # of a public key's line, the key: its comment is a word like others
  keyOf = line: lib.elemAt (lib.splitString " " line) 1;
  keysIn =
    file: map keyOf (lib.filter (line: line != "") (lib.splitString "\n" (builtins.readFile file)));
in
{
  words."a name of the operator's" = private.names;
  values = {
    "an address of ours" =
      lib.concatMap (host: [ host.address ] ++ lib.optional (host ? lanAddress) host.lanAddress) hosts
      ++ map (address: lib.head (lib.splitString "/" address)) [
        private.network.ipv4
        private.network.ipv6
        private.network.gateway4
      ];
    "a key of the mesh" = map (host: host.publicKey) (lib.filter (host: host.publicKey != null) hosts);
    "a host key" = map keyOf (lib.concatMap lib.attrValues (lib.attrValues mesh.hostKeys));
    "a key that signs builds" = lib.concatLists (lib.attrValues mesh.signingKeys);
    "a login key" =
      lib.concatMap keysIn [
        private.loginKeys.agent
        private.loginKeys.sudoer
        private.loginKeys.subagents
      ]
      ++ map keyOf (private.loginKeys.ci ++ lib.attrValues private.userKeys.machines);
    "an identity" = [
      identities.operator
    ]
    ++ lib.attrValues identities.services
    ++ lib.attrValues identities.others
    ++ map (agent: agent.identity) (lib.attrValues identities.agents);
    "our server on Discord" = [ private.discordServer ];
    "a disk" = lib.attrValues private.disks;
  }
  // private.secrets;
}
