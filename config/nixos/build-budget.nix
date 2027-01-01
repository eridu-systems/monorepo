# One limit for the memory of all that the agents' logins (logins.nix) and nix's builds do on a machine whose configuration tells the uid of `agent`, so that
# the kernel kills inside it rather than the machine thrashes, and the turns in which heavy builds start (build-turn.hs). Elsewhere nix-daemon has a limit alone.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.eridu.buildBudget;
  inherit (config.eridu) uids;
  shared = uids ? agent;
  # logind puts a user's sessions in the slice of this name and no other, so nix-daemon joins them there
  slice = "user-${toString uids.agent}";
  queue = "/run/build-queue";
  program = import ../../nix/program.nix pkgs;
in
{
  imports = [ ./uids.nix ];

  options.eridu.buildBudget = {
    heavyBuild = lib.mkOption {
      type = lib.types.ints.positive;
      default = 2048;
      description = "The memory in MiB that has to be free for a heavy build to start. A test run takes 0.6 GB at the median and 3.2 at most. Asking the most of each would start VM tests one by one on an idle machine.";
    };
    sizes = lib.mkOption {
      type = lib.types.attrsOf lib.types.ints.positive;
      default = {
        nixos-test = 4608;
      };
      description = "The same for the builds that need a feature: most VMs of the tests have 3 GB, some 4, and fill them. One that starts with less is killed.";
    };
    freeMemory = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = "Prints the memory in KiB that builds may still use.";
    };
    turn = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = null;
      description = "Returns when a heavy build may start (build-turn.hs).";
    };
    first = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "The users whose builds start before all others', the first of them first.";
    };
  };

  config = lib.mkMerge [
    {
      eridu.buildBudget.freeMemory = pkgs.writeShellApplication {
        name = "free-build-memory";
        runtimeInputs = [ pkgs.gawk ];
        text = ''
          budget=/sys/fs/cgroup/${
            if shared then "user.slice/${slice}.slice" else "system.slice/nix-daemon.service"
          }
          available=$(awk '/^MemAvailable/ { print $2 }' /proc/meminfo)
          # it is missing until the daemon's first start
          limit=$(cat $budget/memory.max 2>/dev/null || echo max)
          if [ "$limit" != max ]; then
            # the kernel drops the file cache before it kills
            used=$(awk '$1 ~ /^(anon|shmem|kernel)$/ { sum += $2 } END { print sum }' $budget/memory.stat)
            swapped=$(cat $budget/memory.swap.current)
            # compressed in RAM, it takes a third
            left=$(((limit - used - swapped / 3) / 1024))
            available=$((left < available ? left : available))
          fi
          echo "$available"
        '';
      };
      # the build dies, not the daemon with it
      systemd.services.nix-daemon.serviceConfig.OOMPolicy = "continue";
    }
    (lib.mkIf (!shared) {
      # a machine of `builders` (builds.nix) may say less
      systemd.services.nix-daemon.serviceConfig.MemoryMax = lib.mkDefault "50%";
    })
    (lib.mkIf shared {
      systemd.slices.${slice}.sliceConfig = {
        CPUWeight = 10;
        MemoryMax = "60%";
        # what is swapped to zram stays in RAM, at a third of its size, and counts for no slice
        MemorySwapMax = "4G";
      };
      systemd.services.nix-daemon.serviceConfig.Slice = "${slice}.slice";
      # systemd's 100, and 200 for the services below it, would have the kernel kill an ssh-agent before a ghc. This makes it 0 for them.
      systemd.services."user@${toString uids.agent}" = {
        overrideStrategy = "asDropin";
        restartIfChanged = false;
        serviceConfig.OOMScoreAdjust = -100;
      };

      eridu.buildBudget.turn = pkgs.writeShellApplication {
        name = "build-turn";
        text = ''
          exec ${
            lib.getExe (program "build-turn" { main = ./build-turn.hs; })
          } ${queue} ${lib.getExe cfg.freeMemory} ${toString cfg.heavyBuild} "$@"
        '';
      };
      environment.systemPackages = [ cfg.turn ];
      systemd.tmpfiles.rules = [
        "d ${queue} 0777 root root -"
        "f ${queue}/starts 0666 root root -"
      ];
    })
  ];
}
