# Tells Patricia once when an agent's model has refused its requests or its folds', or hasn't answered them, for ten minutes, or when its program ends each time it starts, as the agent itself can't say so. If the agent is Patricia, Opus-5 is told too.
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
  tell = name: ''
    ${
      as name
        [ ]
        [
          agents.${name}.program
          "told"
          "the refusals"
        ]
    } <<< "$said"
  '';
in
{
  systemd.services.refusals-alarm = {
    description = "tell Patricia which agents get no answer from their model or don't start";
    startAt = "*:0/5";
    serviceConfig = {
      Type = "oneshot";
      StateDirectory = "refusals-alarm";
    };
    script = ''
      cd "$STATE_DIRECTORY"
      touch told
      : > now
      said=
      about=
      # NAME LEDGER COMMAND…
      check() {
        local name=$1 ledger=$2 branch since why
        shift 2
        [ -e "$ledger" ] || return 0
        while IFS=$'\t' read -r branch since why; do
          echo "$name $branch $since" >> now
          grep -qxF "$name $branch $since" told && continue
          said+="$name, on $branch, since $since: $why"$'\n'
          about+=" $name "
        done < <("$@" < /dev/null)
      }
      restarting() {
        local name=$1 restarts before
        restarts=$(systemctl show -P NRestarts "merkavah-v3-$name.service")
        before=$(cat "restarts-$name" 2> /dev/null || echo "$restarts")
        echo "$restarts" > "restarts-$name"
        [ "$((restarts - before))" -ge 5 ] || return 0
        echo "$name restarts" >> now
        ! grep -qxF "$name restarts" told || return 0
        said+="$name ends each time it starts, $((restarts - before)) times since the last look: journalctl -u merkavah-v3-$name"$'\n'
        about+=" $name "
      }
      ${lib.concatMapStrings (name: ''
        restarting ${name}
        check ${
          lib.escapeShellArgs [
            name
            agents.${name}.environment.MERKAVAH_LEDGER
          ]
        } ${
          as name
            [ ]
            [
              agents.${name}.program
              "refused"
            ]
        }
      '') (lib.attrNames agents)}
      if [ -n "$said" ]; then
        said="These agents get no answer from their model, however often they ask, or don't start. One whose folds are refused stands still too:"$'\n\n'"$said"
        ${tell "patricia"}
        if [[ $about == *" patricia "* ]]; then
          ${tell "opus-5"}
        fi
      fi
      mv now told
    '';
  };
}
