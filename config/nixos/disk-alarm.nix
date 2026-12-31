# Tells Patricia once when the disk of this machine or of eridu is more than 85% full, and again only after it has been under 80%: SQLite, and so every agent's ledger, fails when it fills. Eridu has no agents, so this machine looks there, as the user that it sends the copies of its ledgers to (ledger-copies.nix).
{
  config,
  lib,
  pkgs,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  agents = config.eridu.agentPrograms;
  as = import ./merkavah-v3/as-agent.nix {
    inherit lib;
    inherit (pkgs) coreutils;
  } agents;
in
{
  systemd.services.disk-alarm = {
    description = "tell Patricia when a disk is nearly full";
    startAt = "*:0/5";
    path = [
      pkgs.gawk
      pkgs.openssh
    ];
    serviceConfig = {
      Type = "oneshot";
      StateDirectory = "disk-alarm";
    };
    script = ''
      # MACHINE PERCENT
      check() {
        local told=$STATE_DIRECTORY/$1 used=$2
        if [ "$used" -gt 85 ] && [ ! -e "$told" ]; then
          ${
            as "patricia"
              [ ]
              [
                agents.patricia.program
                "told"
                "the disk"
              ]
          } <<< "The disk of $1 is $used% full. What is kept there, ledgers or their copies, fails when it fills, so somebody has to free space before then."
          touch "$told"
        elif [ "$used" -lt 80 ]; then
          rm -f "$told"
        fi
      }
      used=$(df --output=pcent / | tail -n 1 | tr -dc 0-9)
      check ${me} "$used"
      ${lib.optionalString (me != "eridu") ''
        # its own percentage counts the space that is reserved as free, which df doesn't
        sizes=$(sftp -q -b - -i ${mesh.loginKeyFile} -o ConnectTimeout=20 ledgers-of-${me}@${mesh.hosts.eridu.address} <<< "df /copies")
        used=$(awk 'END { used = 100 * $2 / ($2 + $3); print int(used) + (used > int(used)) }' <<< "$sizes")
        check eridu "$used"
      ''}
    '';
  };
}
