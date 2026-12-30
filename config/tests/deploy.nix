# eridu-deploy (nixos/deploy) with a flake whose toplevel is a stand-in, built on a second machine as nixos/builder.nix lets
# eridu in. It checks what it refuses, a deploy, by hand and by the unit that eridu.deploy.user starts, the way back from a switch that fails, and
# a deploy of ur, which has eridu deploy first, and there the agents, with programs that are stand-ins: they are checked before the switch, restarted if they are others now, and have to go on after it.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; }) agentKey;
  signingKey = pkgs.runCommand "signing-key" { nativeBuildInputs = [ pkgs.nix ]; } ''
    mkdir $out
    export NIX_STATE_DIR=$TMPDIR
    nix-store --generate-binary-cache-key mattock-test-1 $out/secret $out/public
  '';
  key = builtins.readFile "${agentKey}/key.pub";
  mesh = import ./deploy-mesh.nix { inherit key; };
  deployed =
    { lib, ... }:
    {
      imports = [
        ../nixos/deploy
        mesh
        nix
      ];
      config = {
        eridu.deploy.repository = "http://eridu/eridu.git";
        nix.settings.extra-substituters = [ "http://mattock:5000" ];
        nix.settings.trusted-public-keys = [ (builtins.readFile "${signingKey}/public") ];
        nix.buildMachines = [
          {
            hostName = "mattock";
            protocol = "ssh-ng";
            system = "x86_64-linux";
            sshUser = "deploy";
            sshKey = "/root/builder";
          }
        ];
        environment.systemPackages = [
          (lib.hiPrio (pkgs.writeShellScriptBin "nixos-version" "cat /etc/revision"))
        ];
        services.openssh.enable = true;
      };
    };
  nix = {
    nix.settings.experimental-features = [
      "nix-command"
      "flakes"
    ];
    nix.settings.substituters = pkgs.lib.mkForce [ ];
    virtualisation.writableStore = true;
    environment.systemPackages = [ pkgs.git ];
  };
in
pkgs.testers.runNixOSTest {
  name = "deploy";
  nodes.eridu = {
    imports = [ deployed ];
    eridu.deploy.healthy = [ "nginx.service" ];
    eridu.deploy.from = "ur";
    # Collects garbage. The deploy names it by the toplevel, which bash keeps in the environment (`_`), where the collector would find it, so it starts itself again.
    environment.etc.check-agents.source = pkgs.writeShellScript "check-agents" ''
      [ "$again" ] || again=1 exec ${pkgs.runtimeShell} "$0"
      nix-store --gc
    '';
    networking.firewall.allowedTCPPorts = [ 80 ];
    services.nginx.enable = true;
    services.nginx.virtualHosts.eridu.root = "/srv/git";
  };
  nodes.ur = {
    imports = [ deployed ];
    eridu.deploy.first = "eridu";
    eridu.deploy.settling = 5;
    eridu.deploy.staying = map (name: "merkavah-v3-${name}.service") [
      "astra"
      "patricia"
      "asleep"
      "restless"
      "gone"
    ];
    users.users = pkgs.lib.genAttrs [ "astra" "patricia" ] (name: {
      isSystemUser = true;
      group = name;
      home = "/srv/${name}";
      createHome = true;
    });
    users.groups = {
      astra = { };
      patricia = { };
    };
    systemd.services =
      pkgs.lib.genAttrs [ "merkavah-v3-astra" "merkavah-v3-patricia" "merkavah-v3-gone" ] (unit: {
        wantedBy = [ "multi-user.target" ];
        serviceConfig = {
          # a user can compare a program only with that of its own process
          User = pkgs.lib.mkIf (unit != "merkavah-v3-gone") (pkgs.lib.removePrefix "merkavah-v3-" unit);
          ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
          Restart = "always";
          RestartSec = 1;
        };
      })
      // {
        merkavah-v3-restless = {
          wantedBy = [ "multi-user.target" ];
          unitConfig.StartLimitIntervalSec = 0;
          serviceConfig = {
            ExecStart = "${pkgs.coreutils}/bin/sleep 2";
            Restart = "always";
            RestartSec = 1;
          };
        };
        merkavah-v3-asleep.serviceConfig.ExecStart = "${pkgs.coreutils}/bin/sleep infinity";
      };
    environment.etc.check-agents.source = pkgs.lib.getExe (
      pkgs.callPackage ../nixos/merkavah-v3/check.nix { } {
        agents = pkgs.lib.genAttrs [ "astra" "patricia" ] (name: {
          program = "${pkgs.writeShellScript "agent" ''
            cd "$(dirname "$MERKAVAH_LEDGER")"
            case $1 in
              check)
                [ -z "$(ls "$MERKAVAH_BUILT")" ] && touch checked && cat main.hs
                # what the unit runs, unless there is something to add
                cat ${pkgs.coreutils}/bin/coreutils $([ ! -e other ] || echo other) > "$MERKAVAH_BUILT/new"
                ;;
              told) { echo "$2, to $MERKAVAH_BRANCH:"; cat; } >> ledger.db ;;
            esac
          ''}";
          environment = {
            MERKAVAH_LEDGER = "/srv/${name}/ledger.db";
            MERKAVAH_MAIN = "/srv/${name}/main.hs";
            MERKAVAH_BUILT = "/srv/${name}/built";
            MERKAVAH_BRANCH = name;
          };
        });
        tell = "patricia";
      }
    );
  };
  node.specialArgs = {
    inherit (import ./login-keys.nix { inherit pkgs; }) loginKeys;
  };
  nodes.mattock =
    { lib, ... }:
    {
      imports = [
        ../nixos/builder.nix
        mesh
        nix
      ];
      services.openssh.enable = true;
      services.openssh.settings.AllowUsers = lib.mkForce [ "deploy" ];
      users.users.deploy.openssh.authorizedKeys.keys = lib.mkForce [
        "restrict ${key}"
      ];
      services.harmonia.cache = {
        enable = true;
        signKeyPaths = [ "${signingKey}/secret" ];
        settings.bind = "[::]:5000";
      };
      networking.firewall.allowedTCPPorts = [ 5000 ];
      nix.settings.sandbox = false;
    };
  testScript = ''
    start_all()
    eridu.wait_for_unit("nginx.service")
    eridu.wait_for_unit("sshd.service")
    mattock.wait_for_unit("sshd.service")
    eridu.succeed("install -m 600 ${agentKey}/key /root/builder")
    eridu.succeed("git config --global user.name test && git config --global user.email test@example.org")
    eridu.succeed("mkdir -p /srv/git && git init -q --bare -b main /srv/git/eridu.git && git init -q -b main /root/work && cp ${./deploy-flake.nix} /root/work/flake.nix")

    def commit(switch="true", build="true", branch="main"):
        eridu.succeed(f"cd /root/work && git checkout -q -B {branch} && echo '{switch}' > switch && echo '{build}' > build && git add . && git commit -q --allow-empty -m change && git push -q /srv/git/eridu.git {branch} && git -C /srv/git/eridu.git update-server-info")
        return eridu.succeed("git -C /root/work rev-parse HEAD").strip()

    def refused(base, revision, why, expected=1):
        status, said = eridu.execute(f"eridu-deploy {base} {revision} 2>&1")
        assert status == expected and why in said, (status, said)
        assert eridu.succeed("cat /etc/revision").strip() == running

    running = first = commit()
    second = commit()
    third = commit(switch="exit 1")
    broken = commit(build="exit 1")
    last = commit()
    aside = commit(branch="aside")
    eridu.succeed(f"echo {first} > /etc/revision")

    with subtest("what isn't a commit, a wrong base, and a commit that isn't on main are refused"):
        refused(first, "main", "isn't a full commit hash")
        refused(second, third, f"eridu runs {first}, not {second}")
        refused(first, aside, "isn't on main")

    with subtest("a builder that can't be reached, or whose host key isn't known, is a refusal"):
        refused(first, second, "deploy@mattock can't be reached")
    eridu.succeed("rm -f /etc/ssh/ssh_known_hosts && ssh-keyscan mattock > /etc/ssh/ssh_known_hosts")

    # the check of the agents collects garbage
    with subtest("a deploy builds on mattock, copies the closure and switches"):
        said = eridu.succeed(f"eridu-deploy {first} {second} 2>&1")
        assert said.count("copying path") == 2 and f"eridu runs {second}" in said, said
        running = eridu.succeed("cat /etc/revision").strip()
        assert running == second, running

    with subtest("a closure that mattock doesn't serve is refused"):
        mattock.succeed("systemctl stop harmonia.socket harmonia.service")
        refused(second, third, "can't be copied here")
        mattock.succeed("systemctl start harmonia.socket")

    with subtest("a commit that doesn't build is refused"):
        refused(second, broken, "toplevel.drv", expected=4)

    with subtest("an older commit than what runs is refused"):
        refused(second, first, "isn't an ancestor")

    with subtest("a switch that fails goes back, and only what is missing is copied"):
        status, said = eridu.execute(f"eridu-deploy {second} {third} 2>&1")
        assert status == 3 and said.count("copying path") == 1 and f"eridu goes back to {second}" in said and "\nthe switch failed" in said, (status, said)
        assert eridu.succeed("cat /etc/revision").strip() == second

    def start(unit, user="deploy"):
        return eridu.execute(f"runuser -u {user} -- systemctl --no-ask-password start {unit} 2>&1")

    with subtest("eridu.deploy.user starts the deploy of a commit, and nothing else"):
        assert start(f"eridu-deploy@{last}.service", "nobody")[0] != 0
        assert start("eridu-deploy@main.service")[0] != 0
        assert start("nginx.service")[0] != 0
        assert eridu.succeed("cat /etc/revision").strip() == second
        assert start(f"eridu-deploy@{broken}.service")[0] != 0
        said = eridu.succeed(f"journalctl --quiet --unit=eridu-deploy@{broken}.service --output=cat --lines=1 _TRANSPORT=stdout")
        assert said == f"{broken} doesn't build\n", said
        status, said = start(f"eridu-deploy@{last}.service")
        assert status == 0, said
        assert eridu.succeed("cat /etc/revision").strip() == last
        eridu.succeed(f"systemctl show --property=ActiveState eridu-deploy@{last}.service | grep -x ActiveState=inactive")

    with subtest("ur deploys a commit once eridu has, and a commit that eridu goes back from changes neither"):
        both = commit()
        failing = commit(switch="[ $(cat /proc/sys/kernel/hostname) = ur ] || exit 1")
        ur.succeed("install -m 600 ${agentKey}/key /root/builder && rm -f /etc/ssh/ssh_known_hosts && ssh-keyscan mattock eridu > /etc/ssh/ssh_known_hosts")
        ur.succeed(f"echo {last} > /etc/revision")
        said = ur.succeed(f"eridu-deploy {last} {both} 2>&1")
        assert f"ur runs {both}" in said, said
        assert eridu.succeed("cat /etc/revision") == ur.succeed("cat /etc/revision") == both + "\n"
        status, said = ur.execute(f"eridu-deploy {both} {failing} 2>&1")
        assert status == 1 and f"eridu didn't deploy {failing}, so ur stays on {both}: the switch failed" in said, (status, said)
        assert ur.succeed("cat /etc/revision").strip() == both

    with subtest("an agent whose program doesn't compile with what is deployed doesn't hold it up, and Patricia is told"):
        for name in ["astra", "patricia"]:
            ur.succeed(f"runuser -u {name} -- mkdir /srv/{name}/built && runuser -u {name} -- touch /srv/{name}/built/agents")
        ur.succeed("runuser -u patricia -- touch /srv/patricia/main.hs && echo 'no fences any more' | runuser -u astra -- tee /srv/astra/main.hs")
        checked = commit()
        said = ur.succeed(f"eridu-deploy {both} {checked} 2>&1")
        assert said.index("astra: no fences any more") < said.index("switching to") and f"ur runs {checked}" in said, said
        ur.succeed("test -e /srv/patricia/checked")
        told = ur.succeed("cat /srv/patricia/ledger.db")
        assert "the deploy, to patricia:" in told and checked[:10] in told and "astra: no fences any more" in told and "patricia: " not in told, told

    with subtest("an agent is restarted if its program is another with what is deployed, and only then"):
        def runs():
            return [ur.succeed(f"systemctl show --property=InvocationID --value merkavah-v3-{name}.service") for name in ["astra", "patricia"]]

        before = runs()
        same = commit()
        ur.succeed(f"eridu-deploy {checked} {same} 2>&1")
        assert runs() == before
        ur.succeed("echo 9 > /srv/patricia/other")
        checked = commit()
        ur.succeed(f"eridu-deploy {same} {checked} 2>&1")
        after = runs()
        assert after[0] == before[0] and after[1] != before[1], (before, after)
        ur.succeed("rm /srv/patricia/other")

    with subtest("a deploy that takes a unit away is well, though one is down and one keeps ending as before, and one after which another keeps ending goes back"):
        ur.succeed("rm /srv/astra/main.hs")
        without = commit(switch="systemctl stop merkavah-v3-gone || true")
        said = ur.succeed(f"eridu-deploy {checked} {without} 2>&1")
        assert f"ur runs {without}" in said, said
        ending = commit(switch="mkdir -p /run/systemd/system/merkavah-v3-astra.service.d; printf \"[Service]\\nExecStart=\\nExecStart=/run/current-system/sw/bin/sleep 2\\n\" > /run/systemd/system/merkavah-v3-astra.service.d/ends.conf; systemctl daemon-reload; systemctl restart merkavah-v3-astra || true")
        status, said = ur.execute(f"eridu-deploy {without} {ending} 2>&1")
        assert status == 3 and "the health check failed of: merkavah-v3-astra.service" in said and "restless" not in said, (status, said)

    with subtest("ur's key deploys commits and does nothing else"):
        assert ur.execute("ssh -i /root/builder deploy@eridu id")[0] == 2

    with subtest("one deploy runs at a time"):
        eridu.succeed("systemd-run --unit=holder flock /run/eridu-deploy.lock /run/current-system/sw/bin/sleep infinity")
        eridu.wait_until_fails("flock --nonblock /run/eridu-deploy.lock true")
        running = ending
        refused(ending, second, "another deploy is running")
  '';
}
