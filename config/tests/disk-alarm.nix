# nixos/disk-alarm.nix on a disk that fills: Patricia is told once, again if she couldn't be reached, and anew after there was space.
{ pkgs }:
pkgs.testers.runNixOSTest {
  name = "disk-alarm";
  nodes.machine =
    { lib, ... }:
    {
      imports = [ ../nixos/disk-alarm.nix ];
      options.eridu.agentPrograms = lib.mkOption { };
      config = {
        eridu.agentPrograms.patricia = {
          program = "${pkgs.writeShellScript "agent" ''
            [ ! -e /srv/patricia/away ] || exit 1
            { echo "$2:"; cat; } >> "$MERKAVAH_LEDGER"
          ''}";
          environment.MERKAVAH_LEDGER = "/srv/patricia/ledger.db";
        };
        users.users.patricia = {
          isSystemUser = true;
          group = "patricia";
        };
        users.groups.patricia = { };
        systemd.tmpfiles.rules = [ "d /srv/patricia 0700 patricia patricia -" ];
        systemd.timers.disk-alarm.enable = false;
        systemd.services.disk-alarm.path = lib.mkBefore [
          (pkgs.writeShellScriptBin "df" "echo Use%; echo \" $(cat /srv/used)%\"")
        ];
      };
    };
  testScript = ''
    def check(used):
        machine.succeed(f"echo {used} > /srv/used")
        return "systemctl start disk-alarm.service"

    def told():
        return machine.succeed("cat /srv/patricia/ledger.db 2>/dev/null || true").count("the disk:")

    machine.wait_for_unit("multi-user.target")
    machine.succeed(check(85))
    assert told() == 0

    with subtest("one that can't be told is told at the next look"):
        machine.succeed("touch /srv/patricia/away")
        machine.fail(check(86))
        machine.succeed("rm /srv/patricia/away")
        machine.succeed(check(86))
        assert "is 86% full" in machine.succeed("cat /srv/patricia/ledger.db")

    with subtest("once, until there was space"):
        for used, times in [(95, 1), (80, 1), (90, 1), (79, 1), (90, 2)]:
            machine.succeed(check(used))
            assert told() == times, (used, told())
  '';
}
