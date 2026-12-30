# Tells Patricia once when the disk is more than 85% full, and again only after it has been under 80%: SQLite, and so every agent's ledger, fails when it fills.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  agents = config.eridu.agentPrograms;
  as = import ./merkavah-v3/as-agent.nix {
    inherit lib;
    inherit (pkgs) coreutils;
  } agents;
in
{
  systemd.services.disk-alarm = {
    description = "tell Patricia when the disk is nearly full";
    startAt = "*:0/5";
    serviceConfig = {
      Type = "oneshot";
      StateDirectory = "disk-alarm";
    };
    script = ''
      told=$STATE_DIRECTORY/told
      used=$(df --output=pcent / | tail -n 1 | tr -dc 0-9)
      if [ "$used" -gt 85 ] && [ ! -e "$told" ]; then
        ${
          as "patricia"
            [ ]
            [
              agents.patricia.program
              "told"
              "the disk"
            ]
        } <<< "The disk of ${config.networking.hostName} is $used% full. Every agent's ledger fails when it fills, so somebody has to free space before then."
        touch "$told"
      elif [ "$used" -lt 80 ]; then
        rm -f "$told"
      fi
    '';
  };
}
