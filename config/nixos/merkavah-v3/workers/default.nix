# The workers of the tasks on the message board (src/Tasks.hs), as the user `agent`, whose slice limits all that there are (../../build-budget.nix): the service `tasks` runs the command `worker` for each. Relayer is ur's.
# ~/subagents has id (ssh, whose public half is among the login keys), relayer-key and discord-webhook (the address through which finished tasks are told of), made once by hand, and in workers/NAME each worker's ledger.
{
  config,
  lib,
  pkgs,
  merkavah,
  private,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  home = "/home/agent/subagents";
  land = pkgs.writeShellApplication {
    name = "land";
    runtimeInputs = [ (pkgs.callPackage ../../merge-runner/format.nix { }) ];
    excludeShellChecks = [ "SC2016" ]; # Nix's variables
    text = builtins.readFile ../land.sh;
  };
  worktree = pkgs.writeShellApplication {
    name = "worktree";
    text = ''
      # Makes the agent's own worktree of eridu's main, once, and prints where it is.
      repository=${home}/eridu
      mine=${home}/work/$MERKAVAH_BRANCH
      [ -d "$repository" ] || git clone --quiet git@eridu:/data/git/eridu.git "$repository"
      if [ ! -d "$mine" ]; then
        git -C "$repository" fetch --quiet origin
        git -C "$repository" worktree prune
        git -C "$repository" worktree add --quiet -B "$MERKAVAH_BRANCH" "$mine" origin/main
        git -C "$repository" config extensions.worktreeConfig true
        git -C "$mine" config --worktree user.name "$MERKAVAH_BRANCH"
      fi
      echo "$mine"
    '';
  };
  program = merkavah.lib.agent {
    name = "eridu-worker";
    main = ./main.hs;
    libraries = import ./library.nix;
  };
  tasks = merkavah.lib.agent {
    name = "eridu-tasks";
    main = ./tasks.hs;
    libraries = import ./library.nix;
  };
  building = merkavah.lib.agent {
    name = "building";
    main = ./building.hs;
    libraries = import ./library.nix;
  };
  known = import ../known.nix {
    inherit
      lib
      pkgs
      mesh
      private
      ;
  };
  environment = {
    RELAYER = "http://${mesh.hosts.ur.address}:8200/v1";
    RELAYER_KEY = "${home}/relayer-key";
    MERKAVAH_FEEDBACK = "@board";
    MERKAVAH_SEARXNG = "http://${mesh.hosts.ur.address}:8888";
    XDG_DATA_HOME = "${home}/share";
    GIT_SSH_COMMAND = "ssh -i ${home}/id -o IdentitiesOnly=yes -o BatchMode=yes";
    EMAIL = "swarm@eridu.systems";
    PATH = "${
      lib.makeBinPath [
        land
        worktree
        (pkgs.callPackage ../../ci/status.nix { })
        pkgs.curl
        pkgs.ffmpeg-headless
        pkgs.mupdf-headless
        pkgs.ripgrep
      ]
    }:/run/wrappers/bin:/etc/profiles/per-user/agent/bin:/run/current-system/sw/bin";
  };
  worker = pkgs.writeShellApplication {
    name = "worker";
    text = ''
      # worker NAME: a new worker, or one that there was, works until it has nothing left to do, and prints what it has to say.
      # It is a service, so that it isn't lost with who runs this. The session's process, which the workers share, goes on in the unit of whichever began it, so each run has a unit of its own, and the lock is what lets one at a time work under a name.
      # flock becomes the worker, which so is the process that stopping the unit kills, and keeps the lock until it ends.
      mkdir -p "${home}/workers/$1"
      exec systemd-run --user --quiet --collect --pipe --wait --unit="worker-$1-$$" --working-directory="${home}/workers/$1" --property=KillMode=process --property=LimitCORE=0 \
        ${
          lib.escapeShellArgs (lib.mapAttrsToList (name: value: "--setenv=${name}=${value}") environment)
        } \
        --setenv=MERKAVAH_BRANCH="$1" --setenv=MERKAVAH_LEDGER="${home}/workers/$1/ledger.db" ${pkgs.util-linux}/bin/flock --no-fork "${home}/workers/$1/lock" ${lib.getExe program} "$1"
    '';
  };
in
{
  imports = [ ./checks.nix ];

  environment.etc."agents/skills".source = import ../../skills.nix { inherit pkgs private; };
  environment.systemPackages = [
    worker
    building
  ];
  systemd.user.services.tasks = {
    description = "the tasks on the message board";
    wantedBy = [ "default.target" ];
    unitConfig.ConditionUser = "agent";
    environment = environment // {
      WORKERS = "${home}/workers";
      DISCORD_WEBHOOK = "${home}/discord-webhook";
      PATH = lib.mkForce "${
        lib.makeBinPath [
          worker
          config.eridu.buildBudget.freeMemory
          pkgs.coreutils
        ]
      }:/run/current-system/sw/bin";
    };
    preStart = "ln -sfn ${known} $XDG_DATA_HOME/facetious/known";
    serviceConfig = {
      ExecStart = lib.getExe tasks;
      Restart = "always";
      RestartSec = 30;
    };
  };
  # worktrees and workers that nobody has touched for two weeks
  systemd.user.tmpfiles.users.agent.rules = [
    "e ${home}/work - - - 14d"
    "e ${home}/workers - - - 14d"
  ];
}
