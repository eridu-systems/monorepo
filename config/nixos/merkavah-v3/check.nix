# What the deploy runs of the new system before it switches, with the commit (../deploy/deploy.sh): each agent's program is compiled as the agent, with the library that is to come, aside. One that doesn't compile is told (`Become.foresee`), and `tell` hears of all of them. The units of those whose program isn't the one that runs go into the file CHANGED, for the deploy to restart.
# `agents` are the NAME of each, a user, with its program and the environment that says what is whose.
{
  lib,
  writeShellApplication,
  writeShellScript,
  coreutils,
  diffutils,
  systemd,
}:
{ agents, tell }:
let
  as = import ./as-agent.nix { inherit lib coreutils; } agents;
  # PROGRAM PID: exits with 3 if what it compiled isn't what the process runs. GHC makes the same file of the same modules, if its path is the same too: a program has the paths of its source in it.
  compare = writeShellScript "compare" ''
    "$1" check || exit 1
    [ ! -e "$MERKAVAH_BUILT/new" ] || ${diffutils}/bin/cmp --quiet "$MERKAVAH_BUILT/new" "/proc/$2/exe" || exit 3
  '';
in
writeShellApplication {
  name = "check-agents";
  runtimeInputs = [
    coreutils
    systemd
  ];
  text = ''
    said=""
    # NAME MAIN BUILT COMMAND…
    check() {
      local name=$1 main=$2 built=$3 why status=0
      local unit=merkavah-v3-$name.service
      shift 3
      # one that has never started has nothing to compare, and the unit would make the directory as root
      [ -e "$main" ] && [ -d "$built" ] || return 0
      why=$("$@" "$(systemctl show --property=MainPID --value "$unit")") || status=$?
      case $status in
        0) ;;
        3) echo "$unit" >> "$changed" ;;
        *) why="It couldn't be checked: journalctl --unit=eridu-deploy@$rev" ;;
      esac
      [ -z "$why" ] || said+="$name: $why"$'\n'
    }
    rev=$1 changed=''${2:-/dev/null}
    ${lib.concatMapStrings (name: ''
      check ${
        lib.escapeShellArgs [
          name
          agents.${name}.environment.MERKAVAH_MAIN
          agents.${name}.environment.MERKAVAH_BUILT
        ]
      } ${
        as name
          [ "TemporaryFileSystem=${agents.${name}.environment.MERKAVAH_BUILT}:mode=1777" ]
          [
            compare
            agents.${name}.program
          ]
      } < /dev/null
    '') (lib.attrNames agents)}
    [ -n "$said" ] || exit 0
    said="These agents' programs were compiled with the library of ''${rev:0:10}, which is about to go live, and failed. An earlier build of each runs until its main.hs changes:"$'\n\n'"$said"
    echo "$said"
    ${
      as tell
        [ ]
        [
          agents.${tell}.program
          "told"
          "the deploy"
        ]
    } <<< "$said"
  '';
}
