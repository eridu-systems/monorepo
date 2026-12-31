# nixos/builds.nix over the mesh, between a hub that builds only what has preferLocalBuild (eridu), a builder (mattock) and
# a machine that only sends (adze). It checks who builds what, and what a login that nix doesn't trust can't do.
{ pkgs }:
let
  wireguardKeys = import ./mesh-keys.nix;
  addresses = {
    eridu = "10.99.0.1";
    mattock = "10.99.0.2";
    adze = "10.99.0.3";
  };
  keys = pkgs.lib.mapAttrs (
    name: _:
    pkgs.runCommand "keys-${name}"
      {
        nativeBuildInputs = [
          pkgs.nix
          pkgs.openssh
        ];
      }
      ''
        mkdir $out
        export NIX_STATE_DIR=$TMPDIR
        nix-store --generate-binary-cache-key ${name}-1 $out/secret $out/public
        ssh-keygen -q -t ed25519 -N "" -C ${name} -f $out/ed25519
        ssh-keygen -q -t mldsa44-ed25519 -N "" -C ${name} -f $out/mldsa44-ed25519
      ''
  ) addresses;
  machine =
    name:
    { nodes, lib, ... }:
    {
      imports = [
        ../nixos/wireguard.nix
        ../nixos/cache.nix
        ../nixos/builds.nix
      ];
      networking.wireguardMesh = {
        hosts = lib.mapAttrs (host: address: {
          inherit address;
          publicKey = wireguardKeys.${host}.public;
        }) addresses;
        endpoint = nodes.eridu.networking.primaryIPAddress;
        privateKeyFile = "/etc/wg0.key";
        caches = [ ];
        signingKeys = lib.mapAttrs (_: key: [ (lib.fileContents "${key}/public") ]) keys;
        hostKeys = lib.mapAttrs (
          host: key:
          # adze logs in with its ed25519 one, as its other isn't known
          lib.genAttrs ([ "ed25519" ] ++ lib.optional (host != "adze") "mldsa44-ed25519") (
            type: lib.fileContents "${key}/${type}.pub"
          )
        ) keys;
      };
      environment.etc."wg0.key" = {
        text = wireguardKeys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = lib.mkForce "";
      services.openssh = {
        enable = true;
        hostKeys =
          map
            (type: {
              inherit type;
              path = "/etc/ssh/host_${type}";
            })
            [
              "ed25519"
              "mldsa44-ed25519"
            ];
      };
      systemd.tmpfiles.rules = [
        "C /etc/ssh/host_ed25519 0600 root root - ${keys.${name}}/ed25519"
        "C /etc/ssh/host_mldsa44-ed25519 0600 root root - ${keys.${name}}/mldsa44-ed25519"
        "C ${
          if name == "eridu" then "/data/nix-serve" else "/persist/nix-signing"
        }/secret-key 0600 root root - ${keys.${name}}/secret"
      ];
      users.users.alice.isNormalUser = true;
      nix.settings.experimental-features = [ "nix-command" ];
      nix.settings.substituters = lib.mkForce [ ];
      nix.settings.sandbox = false;
      virtualisation.writableStore = true;
      environment.etc."build.nix".text = ''
        { name, local ? false, input ? null, script ? "", requiredSystemFeatures ? [ ] }: derivation {
          inherit name input requiredSystemFeatures;
          preferLocalBuild = local;
          system = "x86_64-linux";
          PATH = "/run/current-system/sw/bin";
          builder = "/run/current-system/sw/bin/bash";
          args = [ "-c" "''${script} cat /etc/hostname $input > $out" ];
        }
      '';
    };
in
pkgs.testers.runNixOSTest {
  name = "builds";
  nodes = {
    eridu = {
      imports = [ (machine "eridu") ];
      networking.nftables.enable = true;
      virtualisation.memorySize = 3072;
      # the test driver's machines panic at any OOM, a cgroup's too
      boot.kernel.sysctl."vm.panic_on_oom" = pkgs.lib.mkForce 0;
    };
    mattock = {
      imports = [ (machine "mattock") ];
      virtualisation.memorySize = 2048;
      users.users.agent.isNormalUser = true;
      eridu.uids.agent = 1000;
      eridu.buildBudget.heavyBuild = 256;
    };
    adze = machine "adze";
  };
  testScript = ''
    start_all()
    for node in [eridu, mattock, adze]:
        node.wait_for_unit("multi-user.target")
    for node in [eridu, adze]:
        node.wait_until_succeeds("ping -c1 -W2 10.99.0.2")

    def command(expression, options=""):
        return f"nix-build --no-out-link {options} -E 'import /etc/build.nix {{ {expression} }}'"

    def built(node, expression, options=""):
        return node.succeed("cat $(" + command(expression, options) + ")").split()

    def refused(node, expression, reason, options=""):
        status, said = node.execute(f"timeout 60 {command(expression, options)} 2>&1")
        assert status not in [0, 124] and reason in said, (status, said)

    TO_ERIDU = "--store ssh-ng://nixbuild@eridu?ssh-key=/etc/ssh/host_mldsa44-ed25519 --eval-store auto"
    LOCAL = '(import /etc/build.nix { name = "%s"; local = true; })'

    with subtest("eridu builds what has preferLocalBuild, and sends the rest with its signed inputs, for any user"):
        assert built(eridu, 'name = "local"; local = true;') == ["eridu"]
        assert built(eridu, 'name = "sent"; input = ' + LOCAL % "input" + ";") == ["mattock", "eridu"]
        said = eridu.succeed("su alice -c " + '"' + command('name = \\"alice\\";') + ' 2>&1"')
        assert "on 'ssh-ng://nixbuild@mattock'" in said, said
        print(said)

    with subtest("a machine that takes no builds sends its own"):
        assert built(adze, 'name = "from-adze"; input = ' + LOCAL % "adze-input" + ";") == ["mattock", "adze"]

    with subtest("a machine logs in with its ML-DSA key once the others know it"):
        logins = [line.split() for line in mattock.succeed("journalctl -t sshd-session --no-pager -o cat | grep 'Accepted publickey for nixbuild'").splitlines()]
        assert {(login[5], login[9]) for login in logins} == {("10.99.0.1", "MLDSA44-ED25519"), ("10.99.0.3", "ED25519")}, logins

    with subtest("eridu builds only what has preferLocalBuild for the others, too"):
        assert built(mattock, 'name = "to-eridu"; local = true;', "--max-jobs 0") == ["eridu"]
        path = mattock.succeed(f"nix build --impure --no-link --print-out-paths {TO_ERIDU} --expr '" + LOCAL % "straight" + "'").strip()
        assert eridu.succeed(f"cat {path}").strip() == "eridu"
        status, said = mattock.execute(f"timeout 60 nix build --impure --no-link {TO_ERIDU} --max-jobs 4 --expr 'import /etc/build.nix {{ name = \"big\"; }}' 2>&1")
        assert status == 1 and "eridu builds only what has preferLocalBuild" in said, (status, said)

    with subtest("eridu offers the memory that its daemon may use, not the machine's"):
        offered, _, _ = mattock.succeed("cat < /dev/tcp/10.99.0.1/5001").split()
        assert 0 < int(offered) <= 2**20, offered

    with subtest("a build on eridu dies at the daemon's 1 GB, and the daemon lives"):
        assert eridu.succeed("systemctl show -P MemoryMax nix-daemon").strip() == str(2**30)
        daemon = eridu.succeed("systemctl show -P MainPID nix-daemon")
        refused(mattock, 'name = "hog"; local = true; script = "set -eo pipefail; head -c 1500M /dev/zero | tail -c 1400M > /dev/null;";', "hog.drv", "--max-jobs 0")
        eridu.succeed("journalctl -k | grep -i 'memory cgroup out of memory'")
        assert eridu.succeed("systemctl show -P MainPID nix-daemon") == daemon
        assert built(eridu, 'name = "after"; local = true;') == ["eridu"]

    with subtest("a heavy build waits for its turn on mattock, and another doesn't"):
        mattock.succeed("systemd-run --unit=before /run/current-system/sw/bin/flock /run/build-queue/0-0 /run/current-system/sw/bin/sleep 600")
        adze.succeed(f"({command('name = "heavy"; requiredSystemFeatures = [ "big-parallel" ];')} > /tmp/heavy 2>&1; echo $? >> /tmp/heavy) > /dev/null 2>&1 &")
        mattock.wait_until_succeeds("journalctl -u nix-daemon | grep 'waiting for the heavy builds before this one'", timeout=60)
        assert built(adze, 'name = "light";') == ["mattock"]
        adze.fail("tail -n 1 /tmp/heavy | grep -x 0")
        mattock.succeed("systemctl stop before")
        adze.wait_until_succeeds("tail -n 1 /tmp/heavy | grep -x 0", timeout=60)

    with subtest("an input that no machine signed isn't taken"):
        adze.succeed(command('name = "unsigned"; local = true;', "--option secret-key-files \"\" --store local"))
        unsigned = 'name = "of-unsigned"; input = ' + LOCAL % "unsigned" + ";"
        refused(adze, unsigned, "lacks a signature by a trusted key")
        adze.succeed("nix store sign --all --key-file /persist/nix-signing/secret-key")
        assert built(adze, unsigned) == ["mattock", "adze"]

    with subtest("the login gives a nix daemon and nothing else"):
        said = eridu.succeed("ssh -i /etc/ssh/host_mldsa44-ed25519 nixbuild@mattock 'echo shell' < /dev/null 2>&1 || true")
        assert "shell" not in said, said
        eridu.fail("ssh -o BatchMode=yes -o IdentitiesOnly=yes -i /etc/ssh/host_ed25519 nixbuild@mattock < /dev/null")
        trusted = eridu.succeed("nix store info --json --store 'ssh-ng://nixbuild@mattock?ssh-key=/etc/ssh/host_mldsa44-ed25519'")
        assert '"trusted":false' in trusted.replace(" ", ""), trusted

    with subtest("without a builder, eridu waits and adze builds its own"):
        mattock.crash()
        status, said = eridu.execute("timeout 30 " + command('name = "waits";') + " 2>&1")
        assert status == 124, (status, said)
        assert built(adze, 'name = "alone";') == ["adze"]
  '';
}
