# A deploy to a machine with somebody's session (eridu.deploy.session of nixos/deploy), which another has it do (eridu.deploy.follower): real systems, switched by NixOS' own program, of which only the boot loader is a stand-in.
# A switch leaves the session, the workers and the builds as they are, and one that wouldn't is only the next boot's.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; }) agentKey loginKeys;
  common =
    { lib, ... }:
    {
      imports = [ ../nixos/deploy ];
      eridu.deploy.repository = "http://ur/eridu.git";
      nix.settings.experimental-features = [
        "nix-command"
        "flakes"
      ];
      nix.settings.substituters = lib.mkForce [ ];
      environment.systemPackages = [ pkgs.git ];
      services.openssh.enable = true;
    };
  ending =
    { lib, ... }:
    {
      systemd.services.barley.serviceConfig.ExecStart = lib.mkForce "${pkgs.coreutils}/bin/sleep 2";
    };
  sleeping = "${pkgs.coreutils}/bin/sleep infinity";
in
pkgs.testers.runNixOSTest {
  name = "deploy-session";
  node.specialArgs = { inherit loginKeys; };
  nodes.ur = {
    imports = [ common ];
    eridu.deploy.follower = "mattock";
    eridu.deploy.user = "runner";
    users.users.runner = {
      isSystemUser = true;
      group = "nogroup";
    };
    nix.buildMachines = [
      {
        hostName = "mattock";
        system = "x86_64-linux";
        sshKey = "/root/builder";
      }
    ];
    networking.firewall.allowedTCPPorts = [ 80 ];
    services.nginx.enable = true;
    services.nginx.virtualHosts.ur.root = "/srv/git";
  };
  nodes.mattock =
    { lib, pkgs, ... }:
    {
      imports = [
        common
        ../nixos/builder.nix
        (import ./deploy-mesh.nix { key = builtins.readFile "${agentKey}/key.pub"; })
      ];
      virtualisation.writableStore = true;
      virtualisation.memorySize = 3072;
      virtualisation.cores = 2;
      nix.settings.sandbox = false;
      nix.settings.max-jobs = 4;
      boot.loader.grub.enable = false;
      system.switch.enable = true;
      system.switch.inhibitors.sacks = "8";
      system.build.installBootLoader = lib.mkForce (
        pkgs.writeShellScript "install" "readlink -f /nix/var/nix/profiles/system >> /var/lib/next-boots"
      );
      environment.systemPackages = [
        (lib.hiPrio (pkgs.writeShellScriptBin "nixos-version" "cat /etc/revision"))
      ];

      eridu.deploy = {
        user = "deploy";
        settling = 5;
        session.user = "ada";
      };
      users.users.deploy = {
        extraGroups = [ "systemd-journal" ];
        openssh.authorizedKeys.keys = lib.mkForce [
          "restrict ${builtins.readFile "${agentKey}/key.pub"}"
        ];
      };
      services.openssh.settings.AllowUsers = lib.mkForce [ "deploy" ];

      eridu.uids.agent = 1000;
      users.users.agent = {
        isNormalUser = true;
        uid = 1000;
        linger = true;
      };
      users.users.ada = {
        isNormalUser = true;
        uid = 1001;
      };
      services.getty.autologinUser = "ada";

      systemd.user.services = {
        sound = {
          wantedBy = [ "default.target" ];
          unitConfig.ConditionUser = "ada";
          reload = "touch /tmp/sound-reloaded";
          serviceConfig.ExecStart = sleeping;
        };
        # as nixos/merkavah-v3/workers starts them
        tasks = {
          wantedBy = [ "default.target" ];
          unitConfig.ConditionUser = "agent";
          path = [
            pkgs.systemd
            pkgs.util-linux
          ];
          script = ''
            exec systemd-run --user --quiet --collect --pipe --wait --unit="worker-goat-$$" --property=KillMode=process \
              ${pkgs.util-linux}/bin/flock --no-fork /home/agent/lock ${sleeping}
          '';
        };
      };
      systemd.services = {
        display-manager = {
          wantedBy = [ "multi-user.target" ];
          requires = [ "seat.service" ];
          after = [ "seat.service" ];
          serviceConfig.ExecStart = lib.mkForce sleeping;
        };
        seat.serviceConfig.ExecStart = sleeping;
        barley = {
          wantedBy = [ "multi-user.target" ];
          serviceConfig.ExecStart = sleeping;
        };
      };

      specialisation = {
        same.configuration = { };
        harmless.configuration = {
          environment.etc.harmless.text = "";
          systemd.services.barley.environment.SACKS = "9";
          systemd.services.nix-daemon.environment.SACKS = "9";
          systemd.user.services.tasks.environment.SACKS = "9";
          systemd.user.services.sound.reloadTriggers = [ "9" ];
        };
        sound.configuration.systemd.user.services.sound.environment.SACKS = "9";
        seat.configuration = {
          systemd.services.seat.environment.SACKS = "9";
          system.switch.inhibitors.sacks = lib.mkForce "9";
        };
        graphics.configuration.systemd.tmpfiles.rules = [ "L+ /run/opengl-driver - - - - /var/empty" ];
        ending.configuration = ending;
        stuck.configuration = {
          imports = [ ending ];
          systemd.user.services.sound = {
            environment.SACKS = "9";
            restartIfChanged = false;
          };
        };
      };
    };
  testScript = ''
    start_all()
    ur.wait_for_unit("nginx.service")
    mattock.wait_for_unit("multi-user.target")
    mattock.wait_for_unit("sshd.service")
    ur.succeed("install -m 600 ${agentKey}/key /root/builder && mkdir -p /etc/ssh && rm -f /etc/ssh/ssh_known_hosts && ssh-keyscan mattock > /etc/ssh/ssh_known_hosts")
    ur.succeed("git config --global user.name test && git config --global user.email test@example.org")
    ur.succeed("mkdir -p /srv/git && git init -q --bare -b main /srv/git/eridu.git && git init -q -b main /root/work && cp ${./deploy-session-flake.nix} /root/work/flake.nix")

    def commit(system, kernel=""):
        ur.succeed(f"cd /root/work && echo {system} > system && printf '{kernel}' > kernel && git add . && git commit -q --allow-empty -m change && git push -q /srv/git/eridu.git main && git -C /srv/git/eridu.git update-server-info")
        return ur.succeed("git -C /root/work rev-parse HEAD").strip()

    def follow(revision):
        "How the unit on ur ended: its status and its last line."
        unit = f"eridu-follow@{revision}.service"
        ur.execute(f"runuser -u runner -- systemctl --no-ask-password start {unit}")
        print(mattock.succeed(f"journalctl --no-pager -o cat -u eridu-deploy@{revision}.service"))
        status = int(ur.succeed(f"systemctl show --property=ExecMainStatus --value {unit}"))
        return status, ur.succeed(f"journalctl --quiet --unit={unit} --output=cat --lines=1 _TRANSPORT=stdout").strip()

    def pid(unit, user=None):
        manager = f"--user -M {user}@" if user else ""
        return mattock.succeed(f"systemctl {manager} show --property=MainPID --value '{unit}'").strip()

    def current():
        return mattock.succeed("readlink -f /run/current-system").strip()

    def profile():
        return mattock.succeed("readlink -f /nix/var/nix/profiles/system").strip()

    def next_boot():
        return mattock.succeed("tail -n 1 /var/lib/next-boots").strip()

    def untouched():
        return [mattock.succeed("pgrep -u ada -x bash").strip(), pid("user@1001.service"), pid("sound.service", "ada"), pid("display-manager.service"), pid("user@1000.service"), pid(worker, "agent")]

    first = commit("same")
    mattock.succeed(f"echo {first} > /etc/revision && nix-env --profile /nix/var/nix/profiles/system --set $(readlink -f /run/booted-system)")
    mattock.wait_until_succeeds("pgrep -u ada -x bash", timeout=120)
    mattock.wait_until_succeeds("systemctl --user -M ada@ is-active sound.service", timeout=120)
    mattock.wait_until_succeeds("systemctl --user -M agent@ is-active 'worker-goat-*'", timeout=120)
    worker = mattock.succeed("systemctl --user -M agent@ list-units --plain --no-legend --full 'worker-goat-*'").split()[0]
    before = untouched()
    assert "" not in before and "0" not in before, before

    with subtest("a commit is switched to, while the session, a worker and a build go on"):
        harmless = commit("harmless")
        mattock.succeed("systemd-run --uid=agent --unit=building --property=RemainAfterExit=yes --setenv=PATH=/run/current-system/sw/bin --setenv=HOME=/home/agent nix build --impure --out-link /home/agent/built --expr 'derivation { name = \"slow\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"PATH=/run/current-system/sw/bin; touch /tmp/builds; until [ -e /tmp/release ]; do sleep 1; done; echo done > $out\" ]; }'")
        mattock.wait_until_succeeds("test -e /tmp/builds", timeout=60)
        daemon, tasks, barley = pid("nix-daemon.service"), pid("tasks.service", "agent"), pid("barley.service")
        assert follow(harmless) == (0, f"mattock runs {harmless}")
        assert mattock.succeed("cat /etc/revision").strip() == harmless
        mattock.succeed("test -e /etc/harmless && test -e /tmp/sound-reloaded")
        assert daemon != pid("nix-daemon.service") and tasks != pid("tasks.service", "agent") and barley != pid("barley.service")
        assert untouched() == before, (untouched(), before)
        mattock.succeed("touch /tmp/release")
        mattock.wait_until_succeeds("grep done /home/agent/built", timeout=60)
        assert next_boot() == profile()
    runs = current()

    def waits(revision, why):
        assert follow(revision) == (5, why)
        assert current() == runs and mattock.succeed("cat /etc/revision").strip() == harmless
        assert next_boot() == profile() != runs
        assert untouched() == before, (untouched(), before)

    with subtest("one that would restart a unit of the session is the next boot's"):
        waits(commit("sound"), "sound.service of the session would stop or restart")

    with subtest("and one that would restart what a unit of the session needs, or that NixOS doesn't switch to"):
        waits(commit("seat"), "NixOS wants a boot rather than a switch; display-manager.service would stop or restart")

    with subtest("and one with other drivers"):
        waits(commit("harmless", "other"), "kernel isn't the booted one")
        waits(commit("graphics"), "the graphics drivers aren't the booted ones")

    with subtest("a unit that ran and doesn't go on has it go back, and what waited for the next boot still does"):
        waiting = profile()
        status, said = follow(commit("ending"))
        assert status == 3 and said.startswith("the health check failed of: barley.service"), (status, said)
        assert current() == runs
        mattock.succeed("systemctl is-active barley.service")
        assert next_boot() == profile() == waiting
        assert untouched() == before, (untouched(), before)

    with subtest("it doesn't go back if that would restart a unit of the session"):
        status, said = follow(commit("stuck"))
        assert status == 3 and "going back would disturb the session: sound.service of the session would stop or restart" in said, (status, said)
        assert current() != runs
        assert next_boot() == profile() == waiting
        assert untouched() == before, (untouched(), before)

    with subtest("one that is off is known by ssh's status"):
        mattock.crash()
        last = commit("same")
        ur.execute(f"systemctl start eridu-follow@{last}.service")
        assert ur.succeed(f"systemctl show --property=ExecMainStatus --value eridu-follow@{last}.service").strip() == "255"
  '';
}
