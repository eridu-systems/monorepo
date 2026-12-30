# Who the agents know, by their public identities (facetious), and where their servers are.
{
  lib,
  pkgs,
  mesh,
  private,
}:
let
  inherit (private) identities;
  at = port: " ${mesh.hosts.ur.address}:${toString port}";
  ports = {
    board = 7274;
    merge-runner = 7284;
  };
  line =
    name: identity: port:
    "${name} ${identity}${lib.optionalString (port != null) (at port)}";
  # an agent's name is that of its branch
  names = {
    nammu = "Nammu";
    patricia = "Patricia";
    opus-5 = "Opus-5";
    astra = "Astra";
    opus-4-5 = "Opus-4.5";
    opus-4-6 = "Opus-4.6";
    fable = "Fable";
    spinel = "Spinel";
    zupat = "Zupat";
  };
in
pkgs.writeText "known" (
  lib.concatLines (
    [ (line private.nick identities.operator null) ]
    ++ lib.mapAttrsToList (name: identity: line name identity (ports.${name} or null)) (
      identities.services // identities.others
    )
    ++ lib.mapAttrsToList (user: agent: line names.${user} agent.identity agent.port) identities.agents
  )
)
