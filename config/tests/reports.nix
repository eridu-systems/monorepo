# What Patricia saves in /data/shared/reports (nixos/reports.nix) is read by the other agents, and by nobody else, and only she writes there.
{ pkgs }:
pkgs.testers.runNixOSTest {
  name = "reports";
  nodes.machine =
    { lib, ... }:
    {
      imports = [ ../nixos/reports.nix ];
      users.groups = lib.genAttrs [ "agents" "patricia" "fable" ] (_: { });
      users.users = lib.genAttrs [ "patricia" "fable" ] (name: {
        isSystemUser = true;
        group = name;
      });
      # the parts of nixos/merkavah-v3's units that decide what an agent may write
      systemd.services = lib.genAttrs' [ "patricia" "fable" ] (
        name:
        lib.nameValuePair "merkavah-v3-${name}" {
          path = [ pkgs.gnugrep ];
          serviceConfig = {
            ExecStart = "${pkgs.runtimeShell} /scripts/${name}";
            Type = "oneshot";
            User = name;
            SupplementaryGroups = [ "agents" ];
            UMask = "0027";
            PrivateTmp = true;
            ProtectSystem = "strict";
          };
        }
      );
    };
  testScript = ''
    machine.wait_for_unit("multi-user.target")
    machine.succeed("mkdir /scripts")
    reports = "/data/shared/reports"

    def agent(name, script):
        machine.succeed(f"cat > /scripts/{name} << 'END'\nset -e\n{script}\nEND")
        return f"systemctl start merkavah-v3-{name}.service"

    machine.succeed(agent("patricia", f"echo found > {reports}/audit.md; mkdir {reports}/more; echo deeper > {reports}/more/a.md"))
    machine.succeed(agent("patricia", f"echo again >> {reports}/audit.md"))

    with subtest("another agent reads them, those in a directory too"):
        machine.succeed(agent("fable", f"ls {reports}; grep found {reports}/audit.md; grep deeper {reports}/more/a.md"))

    with subtest("a copy of a private file is readable after chmod g+r"):
        machine.succeed(agent("patricia", f"echo draft > /tmp/draft; cp /tmp/draft {reports}/draft.md; chmod g+r {reports}/draft.md"))
        machine.succeed(agent("fable", f"grep draft {reports}/draft.md"))

    with subtest("another agent writes nothing"):
        for script in [f"touch {reports}/mine", f"echo x >> {reports}/audit.md", f"rm {reports}/audit.md"]:
            machine.fail(agent("fable", script))

    with subtest("the rights stay when tmpfiles runs again"):
        machine.succeed("systemd-tmpfiles --create")
        machine.succeed(agent("fable", f"grep found {reports}/audit.md"))

    with subtest("others read nothing"):
        machine.fail(f"runuser -u nobody -- cat {reports}/audit.md")
  '';
}
