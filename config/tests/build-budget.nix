# nixos/build-budget.nix and lifeline.nix: the agents' logins and nix's builds, which both ask for more than there is, share one limit; meanwhile the
# operator's programs live and someone gets in; and heavy builds start in turn.
{ pkgs }:
let
  hog = pkgs.writeShellScript "hog" ''
    exec ${pkgs.coreutils}/bin/head -c "$1" /dev/zero | ${pkgs.coreutils}/bin/tail -c "$1" | ${pkgs.coreutils}/bin/sleep "''${2:-600}"
  '';
  key = pkgs.runCommand "key" {
    nativeBuildInputs = [ pkgs.openssh ];
  } "mkdir $out && ssh-keygen -q -t ed25519 -N '' -f $out/key";
in
pkgs.testers.runNixOSTest {
  name = "build-budget";
  node.specialArgs.username = "ada";
  nodes.machine = {
    imports = [
      ../nixos/build-budget.nix
      ../nixos/lifeline.nix
    ];
    virtualisation.memorySize = 2560;
    virtualisation.cores = 4;
    # the test driver's machines panic at any OOM, a cgroup's too
    boot.kernel.sysctl."vm.panic_on_oom" = pkgs.lib.mkForce 0;
    zramSwap.enable = true;
    eridu.buildBudget.heavyBuild = 400;
    services.openssh.enable = true;
    eridu.uids = {
      agent = 1000;
      ada = 1001;
      sudoer = 1003;
    };
    users.users = {
      agent = {
        isNormalUser = true;
        linger = true;
      };
      ada = {
        isNormalUser = true;
        linger = true;
      };
      sudoer = {
        isNormalUser = true;
        openssh.authorizedKeys.keyFiles = [ "${key}/key.pub" ];
      };
    };
    nix.settings.sandbox = false;
    nix.settings.substituters = pkgs.lib.mkForce [ ];
    virtualisation.writableStore = true;
  };
  testScript = { nodes, ... }: ''
    import time

    SLICE = "/sys/fs/cgroup/user.slice/user-1000.slice"
    BUILD = """NIX_REMOTE=daemon nix-build --no-out-link -E 'derivation { name = "%s"; system = "x86_64-linux"; builder = "/bin/sh"; args = [ "-c" "%s" ]; }'"""

    def number(path):
        return int(machine.succeed(f"cat {path}"))

    def as_user(user, command, unit=None):
        name = f"--unit={unit}" if unit else ""
        return f"systemd-run --quiet --collect {name} --user -M {user}@ -- {command}"

    machine.wait_for_unit("multi-user.target")
    machine.wait_for_unit("user@1000.service")
    machine.wait_for_unit("user@1001.service")
    total = 1024 * int(machine.succeed("awk '/^MemTotal/ { print $2 }' /proc/meminfo"))

    with subtest("the builds are in the agents' slice, whose limit is most of the memory"):
        machine.succeed(BUILD % ("first", "echo > $out"))
        assert "/user-1000.slice/" in machine.succeed("systemctl show -P ControlGroup nix-daemon")
        assert abs(number(f"{SLICE}/memory.max") - 0.6 * total) < 0.01 * total
        assert number(f"{SLICE}/memory.swap.max") == 4 * 2**30

    with subtest("what a login needs keeps its memory"):
        for group in ["init.scope", "system.slice", "system.slice/sshd.service", "system.slice/systemd-logind.service", "user.slice/user-1001.slice"]:
            assert number(f"/sys/fs/cgroup/{group}/memory.min") >= 64 * 2**20, group

    machine.succeed("install -m 600 ${key}/key /root/key")

    with subtest("builds and logins that ask for more than there is die in their slice, the daemon lives, and a login still works"):
        daemon = machine.succeed("systemctl show -P MainPID nix-daemon")
        machine.succeed(as_user("ada", "${hog} 200M", "desktop"))
        for index in range(3):
            machine.succeed(as_user("agent", "${hog} 1200M", f"hog-{index}"))
            machine.succeed(f"({BUILD % (f'hog-{index}', '${hog} 1200M 60; echo > $out')} > /tmp/build-{index} 2>&1 &) ")
        for _ in range(30):
            machine.succeed("timeout 10 ssh -o StrictHostKeyChecking=no -i /root/key sudoer@localhost true")
            time.sleep(1)
        assert "oom_kill 0" not in machine.succeed(f"cat {SLICE}/memory.events")
        assert number(f"{SLICE}/memory.peak") <= 0.61 * total
        assert machine.succeed("systemctl show -P MainPID nix-daemon") == daemon
        machine.succeed("systemctl is-active --user -M ada@ desktop")
        machine.fail("journalctl -k | grep 'global_oom'")

    # the builds outlive the daemon
    machine.succeed("systemctl kill -s KILL nix-daemon; systemctl stop --user -M agent@ 'hog-*'")

    with subtest("many builds, each small, die before the agents' own session does"):
        machine.succeed(as_user("agent", "${pkgs.coreutils}/bin/sleep infinity", "small"))
        manager = machine.succeed("systemctl show -P MainPID user@1000")
        kills = machine.succeed(f"grep 'oom_kill ' {SLICE}/memory.events")
        for index in range(12):
            machine.succeed(f"({BUILD % (f'small-{index}', '${hog} 400M 60; echo > $out')} > /dev/null 2>&1 &) ")
        machine.wait_until_succeeds(f"! grep -x '{kills.strip()}' {SLICE}/memory.events", timeout=60)
        machine.sleep(10)
        machine.succeed("systemctl is-active --user -M agent@ small")
        assert machine.succeed("systemctl show -P MainPID user@1000") == manager

    machine.succeed("systemctl kill -s KILL nix-daemon; systemctl stop --user -M agent@ 'hog-*'")

    with subtest("heavy builds start when there is memory, by rank and then in the order they came, and one that died holds up none"):
        machine.succeed("rm -f /tmp/order")
        machine.succeed(as_user("agent", "${hog} 1100M", "hog"))
        machine.wait_until_succeeds("test $(${pkgs.lib.getExe nodes.machine.eridu.buildBudget.freeMemory}) -lt 400000")
        machine.fail("timeout 5 build-turn 400 1")
        for name, options in [("one", ""), ("two", ""), ("first", "400 1")]:
            machine.succeed(f"(su agent -c 'build-turn {options} && echo {name} >> /tmp/order' > /tmp/turn-{name} 2>&1 &)")
            machine.sleep(2)
        machine.fail("test -e /tmp/order")
        assert "waiting for memory" in machine.succeed("cat /tmp/turn-one")
        assert "waiting for the heavy builds before" in machine.succeed("cat /tmp/turn-two")
        machine.succeed("systemctl stop --user -M agent@ hog")
        machine.wait_until_succeeds("grep two /tmp/order", timeout=180)
        assert machine.succeed("cat /tmp/order") == "first\none\ntwo\n"
        assert "waited" in machine.succeed("cat /tmp/turn-one")
  '';
}
