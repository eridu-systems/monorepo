# nixos/agents-oom.nix under a memory hog in each class of agent: when the slice runs short, the unit with no preference is
# stopped first, then the one that avoids it, and the ones that omit it live.
{ pkgs }:
let
  hog = pkgs.writeShellScript "hog" ''
    exec ${pkgs.python3}/bin/python3 -c '
    import time
    held = []
    while len(held) < 400:
        held.append(bytearray(b"x" * 1024 * 1024))
        time.sleep(0.05)
    while True:
        time.sleep(3600)
    '
  '';
  hogUnit = score: {
    serviceConfig = {
      Slice = "agents.slice";
      ExecStart = hog;
      OOMScoreAdjust = score;
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "agents-oom";
  nodes.machine = {
    imports = [ ../nixos/agents-oom.nix ];
    virtualisation.memorySize = 1536;
    boot.kernel.sysctl."vm.panic_on_oom" = 0;
    zramSwap = {
      enable = true;
      memoryPercent = 50;
    };
    eridu.agentsMemory = {
      max = "700M";
      swap = "300M";
    };
    eridu.agentsOOM = {
      omit = [
        "agent-root"
        "agent-patricia"
      ];
      avoid = [ "agent-resident" ];
    };
    systemd.services = {
      "agent-worker" = hogUnit 800;
      "agent-resident" = hogUnit 300;
      "agent-patricia" = hogUnit 0;
      "agent-root" = hogUnit (-500);
    };
  };
  testScript = ''
    def stopped():
        return [
            unit
            for unit in ["worker", "resident", "patricia", "root"]
            if machine.get_unit_property(f"agent-{unit}.service", "ActiveState") != "active"
        ]

    machine.wait_for_unit("systemd-oomd.service")
    machine.systemctl("stop agent-*")
    # the units start one at a time, in the order they are to be stopped, each growing by 160 MB/s
    machine.systemctl("start agent-worker.service")
    machine.systemctl("start agent-resident.service")
    machine.systemctl("start agent-patricia.service")
    machine.systemctl("start agent-root.service")

    def wait_stopped(count):
        machine.wait_until_succeeds(f"test $(systemctl list-units --state=failed --plain --no-legend 'agent-*' | wc -l) -ge {count}", timeout=300)

    wait_stopped(1)
    first = stopped()
    wait_stopped(2)
    second = stopped()
    machine.sleep(30)
    print(machine.succeed("journalctl -u systemd-oomd --no-pager"))
    print(first, second, stopped())
    assert first == ["worker"], first
    assert second == ["worker", "resident"], second
    assert stopped() == ["worker", "resident"], stopped()
  '';
}
