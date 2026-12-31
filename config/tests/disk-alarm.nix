# nixos/disk-alarm.nix on a disk that fills: Patricia is told once of each machine's, again if she couldn't be reached, and anew after there was space.
{ pkgs }:
pkgs.testers.runNixOSTest {
  name = "disk-alarm";
  nodes.machine =
    { lib, ... }:
    {
      imports = [ ../nixos/disk-alarm.nix ];
      options.eridu.agentPrograms = lib.mkOption { };
      options.networking.wireguardMesh = lib.mkOption { };
      config = {
        networking.hostName = "ur";
        networking.wireguardMesh = {
          hosts.eridu.address = "192.0.2.1";
          loginKeyFile = "/etc/ssh/key";
        };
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
          (pkgs.writeShellScriptBin "sftp" ''
            used=$(cat /srv/used-on-eridu)
            echo "sftp> df /copies"
            echo "        Size         Used        Avail       (root)    %Capacity"
            echo "        1000         $used         $((100 - used))         200          1%"
          '')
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
    machine.succeed("echo 50 > /srv/used-on-eridu")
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

    with subtest("of eridu's disk too, whatever this one's is"):
        machine.succeed("echo 97 > /srv/used-on-eridu")
        for _ in range(2):
            machine.succeed(check(50))
        assert "disk of eridu is 97% full" in machine.succeed("cat /srv/patricia/ledger.db")
        assert told() == 3
  '';
}
