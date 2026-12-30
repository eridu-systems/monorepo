# nixos/refusals-alarm.nix with agents whose models refuse: Patricia is told once of each, again if she couldn't be reached, and Opus-5 if it is about her.
{ pkgs }:
pkgs.testers.runNixOSTest {
  name = "refusals-alarm";
  nodes.machine =
    { lib, ... }:
    let
      names = [
        "nammu"
        "opus-5"
        "patricia"
      ];
    in
    {
      imports = [ ../nixos/refusals-alarm.nix ];
      options.eridu.agentPrograms = lib.mkOption { };
      config = {
        eridu.agentPrograms = lib.genAttrs names (name: {
          program = "${pkgs.writeShellScript "agent" ''
            cd "$(dirname "$MERKAVAH_LEDGER")"
            case $1 in
              refused) cat refused ;;
              told) [ ! -e away ] || exit 1; { echo "$2:"; cat; } >> ledger.db ;;
            esac
          ''}";
          environment.MERKAVAH_LEDGER = "/srv/${name}/ledger.db";
        });
        users.users = lib.genAttrs names (name: {
          isSystemUser = true;
          group = name;
        });
        users.groups = lib.genAttrs names (_: { });
        systemd.tmpfiles.rules = lib.concatMap (name: [
          "d /srv/${name} 0755 ${name} ${name} -"
          "f /srv/${name}/ledger.db 0644 ${name} ${name} -"
          "f /srv/${name}/refused 0644 ${name} ${name} -"
        ]) names;
        systemd.timers.refusals-alarm.enable = false;
        systemd.services.merkavah-v3-nammu = {
          script = "exit 1";
          serviceConfig.Restart = "always";
          startLimitIntervalSec = 0;
        };
      };
    };
  testScript = ''
    CHECK = "systemctl start refusals-alarm.service"

    def refuse(name, *lines):
        text = "".join(line + "\\n" for line in lines)
        machine.succeed(f"printf '{text}' > /srv/{name}/refused")

    def told(name):
        return machine.succeed(f"cat /srv/{name}/ledger.db").count("the refusals:")

    machine.wait_for_unit("multi-user.target")
    machine.succeed(CHECK)
    assert told("patricia") == 0

    with subtest("one that can't be told is told at the next look, and once"):
        refuse("nammu", "nammu/folds/kudur-1\\t2026-12-24 09:00\\ttoo tall")
        machine.succeed("touch /srv/patricia/away")
        machine.fail(CHECK)
        machine.succeed("rm /srv/patricia/away")
        machine.succeed(CHECK, CHECK)
        assert told("patricia") == 1
        assert "nammu, on nammu/folds/kudur-1, since 2026-12-24 09:00: too tall" in machine.succeed("cat /srv/patricia/ledger.db")

    with subtest("another reason is no news, and another time is"):
        refuse("nammu", "nammu/folds/kudur-1\\t2026-12-24 09:00\\ttoo wide")
        machine.succeed(CHECK)
        assert told("patricia") == 1
        refuse("nammu", "nammu/folds/kudur-1\\t2026-12-24 11:00\\ttoo wide")
        machine.succeed(CHECK)
        assert (told("patricia"), told("opus-5")) == (2, 0)

    with subtest("Opus-5 is told of Patricia"):
        refuse("patricia", "Patricia\\t2026-12-24 12:00\\toverloaded")
        machine.succeed(CHECK)
        assert (told("patricia"), told("opus-5")) == (3, 1)

    with subtest("one that ends each time it starts is told of once"):
        machine.execute("systemctl start merkavah-v3-nammu.service")
        for _ in range(3):
            machine.sleep(5)
            machine.succeed(CHECK)
        assert told("patricia") == 4
        assert "nammu ends each time it starts" in machine.succeed("cat /srv/patricia/ledger.db")
  '';
}
