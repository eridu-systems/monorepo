# nixos/cache.nix over the mesh: a store path one machine built reaches another from its cache. It does only if its key is the one
# in the table, and a cache that has gone off doesn't fail the builds of the others.
{ pkgs }:
let
  wireguardKeys = import ./mesh-keys.nix;
  addresses = {
    eridu = "10.99.0.1";
    mattock = "10.99.0.2";
    ur = "10.99.0.4";
  };
  mattockKey = pkgs.runCommand "signing-key" { nativeBuildInputs = [ pkgs.nix ]; } ''
    mkdir $out
    export NIX_STATE_DIR=$TMPDIR
    nix-store --generate-binary-cache-key mattock-1 $out/secret $out/public
  '';
  machine =
    name:
    { nodes, lib, ... }:
    {
      imports = [
        ../nixos/wireguard.nix
        ../nixos/cache.nix
      ];
      networking.wireguardMesh = {
        hosts = lib.mapAttrs (host: address: {
          inherit address;
          publicKey = wireguardKeys.${host}.public;
        }) addresses;
        endpoint = nodes.eridu.networking.primaryIPAddress;
        privateKeyFile = "/etc/wg0.key";
        caches = [
          "mattock"
          "ur"
        ];
        signingKeys.mattock = [ (builtins.readFile "${mattockKey}/public") ];
      };
      environment.etc."wg0.key" = {
        text = wireguardKeys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = lib.mkForce "";
      nix.settings.substituters = lib.mkForce [ ];
      nix.settings.sandbox = false;
      virtualisation.writableStore = true;
      environment.etc."path.nix".text = ''
        { name }: derivation {
          inherit name;
          system = "x86_64-linux";
          builder = "/run/current-system/sw/bin/bash";
          args = [ "-c" "echo ''${name} > $out" ];
        }
      '';
    };
in
pkgs.testers.runNixOSTest {
  name = "cache";
  nodes = {
    eridu = {
      imports = [ (machine "eridu") ];
      networking.nftables.enable = true;
    };
    mattock = {
      imports = [ (machine "mattock") ];
      systemd.tmpfiles.rules = [
        "C /persist/nix-signing/secret-key 0600 root root - ${mattockKey}/secret"
      ];
      # the key ur makes is known only once it runs
      nix.extraOptions = "!include /etc/nix/ur-key.conf";
      users.users.alice.isNormalUser = true;
    };
    ur = machine "ur";
  };
  testScript = { nodes, ... }: ''
    import re

    start_all()
    for node in [eridu, mattock, ur]:
        node.wait_for_unit("multi-user.target")
    for node in [eridu, ur]:
        node.wait_until_succeeds("ping -c1 -W2 10.99.0.2")

    def build(node, name):
        return node.succeed(f"nix-build --no-out-link --argstr name {name} /etc/path.nix").strip()

    with subtest("what mattock built comes to the others from its cache"):
        path = build(mattock, "from-mattock")
        for node in [eridu, ur]:
            said = node.succeed(f"nix-store --realise {path} 2>&1")
            assert f"copying path '{path}' from 'http://10.99.0.2:5000'" in said, said
            assert node.succeed(f"cat {path}") == "from-mattock\n"

    with subtest("ur made the key it lacked, and what it signs isn't trusted until its public half is in the table"):
        assert ur.succeed("stat -c %a /persist/nix-signing/secret-key").strip() == "600"
        path = build(ur, "from-ur")
        mattock.wait_until_succeeds("curl -sf http://10.99.0.4:5000/nix-cache-info")
        mattock.fail(f"nix-store --realise {path}")
        mattock.fail(f"test -e {path}")

    with subtest("with the key that ur printed as it made it, a user nix doesn't trust can copy what ur built"):
        ur.succeed(f"nix --extra-experimental-features nix-command copy --to file:///tmp/shared/from-ur {path}")
        copy = f"su alice -c 'nix --extra-experimental-features nix-command copy --from file:///tmp/shared/from-ur {path}' 2>&1"
        said = mattock.fail(copy)
        assert "lacks a signature by a trusted key" in said, said
        printed = ur.succeed("journalctl -o cat -u nix-signing-key")
        key = re.search(r'ur = \[ "(\S+)" \];', printed)
        assert key, printed
        mattock.succeed(f"echo 'extra-trusted-public-keys = {key[1]}' > /etc/nix/ur-key.conf")
        mattock.succeed("systemctl restart nix-daemon")
        mattock.succeed(copy)
        assert mattock.succeed(f"cat {path}") == "from-ur\n"

    with subtest("the caches answer on the mesh alone"):
        ur.fail("curl -sf --max-time 3 http://${nodes.mattock.networking.primaryIPAddress}:5000/nix-cache-info")

    with subtest("a cache that has answered and is off now fails no build"):
        mattock.crash()
        build(ur, "alone")
  '';
}
