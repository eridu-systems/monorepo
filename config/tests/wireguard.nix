# nixos/wireguard.nix as the machines run it. eridu is the hub with the public address, mattock and adze behind it, and kiln on mattock's LAN. ur
# has no public key in the table and isn't there: wireguard-new-machine.nix has it.
{ pkgs }:
let
  meshKeys = import ./mesh-keys.nix;
  keys = {
    inherit (meshKeys) eridu mattock adze;
    kiln = meshKeys.ur;
  };
  hosts = nodes: {
    eridu = {
      address = "10.99.0.1";
      publicKey = keys.eridu.public;
    };
    mattock = {
      address = "10.99.0.2";
      publicKey = keys.mattock.public;
      lanAddress = nodes.mattock.networking.primaryIPAddress;
    };
    adze = {
      address = "10.99.0.3";
      publicKey = keys.adze.public;
    };
    ur = {
      address = "10.99.0.4";
      publicKey = null;
    };
    kiln = {
      address = "10.99.0.5";
      publicKey = keys.kiln.public;
      lanAddress = nodes.kiln.networking.primaryIPAddress;
    };
  };
  machine =
    name:
    { nodes, ... }:
    {
      imports = [ ../nixos/wireguard.nix ];
      networking.wireguardMesh = {
        hosts = hosts nodes;
        endpoint = nodes.eridu.networking.primaryIPAddress;
        privateKeyFile = "/etc/wg0.key";
      };
      environment.etc."wg0.key" = {
        text = keys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = pkgs.lib.mkForce "";
      services.openssh.enable = true;
      services.openssh.openFirewall = false;
      environment.systemPackages = [
        pkgs.netcat-openbsd
        pkgs.wireguard-tools
      ];
    };
in
pkgs.testers.runNixOSTest {
  name = "wireguard";
  nodes = {
    eridu = {
      imports = [ (machine "eridu") ];
      networking.nftables.enable = true;
      users.users.alice.isNormalUser = true;
    };
    mattock = {
      imports = [ (machine "mattock") ];
      networking.wireguardMesh.tcpPortsFrom.eridu = [ 8080 ];
      systemd.services.llama-stand-in = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig.ExecStart = "${pkgs.netcat-openbsd}/bin/nc -lk -p 8080";
      };
    };
    adze =
      { lib, ... }:
      {
        imports = [ (machine "adze") ];
        networking.wireguardMesh.endpoint = lib.mkForce "eridu.systems";
        # says that there is no such name until the file has it
        services.dnsmasq.enable = true;
        services.dnsmasq.settings = {
          local = "/systems/";
          addn-hosts = "/run/late-hosts";
        };
      };
    kiln = machine "kiln";
  };
  testScript =
    { nodes, ... }:
    ''
      import re

      start_all()
      for node in [eridu, mattock, adze]:
          node.wait_for_unit("wireguard-wg0.service")

      eridu_public = "${nodes.eridu.networking.primaryIPAddress}"

      with subtest("a machine whose DNS comes late joins by itself"):
          adze.wait_until_succeeds("journalctl -b -u 'wireguard-wg0-peer-*' | grep 'Name or service not known'")
          adze.fail("wg show wg0 peers | grep .")
          adze.succeed(f"echo {eridu_public} eridu.systems > /run/late-hosts", "systemctl kill --signal=HUP dnsmasq")
          adze.wait_until_succeeds("getent ahostsv4 eridu.systems", timeout=30)
          adze.wait_until_succeeds("ping -c1 -W2 10.99.0.1", timeout=60)

      for node in [eridu, mattock]:
          node.wait_until_succeeds("wg show wg0 peers | grep .")

      def received(node):
          return sum(int(line.split()[1]) for line in node.succeed("wg show wg0 transfer").splitlines())

      with subtest("every machine with a key reaches every other over the mesh, and knows them by name"):
          for node in [eridu, mattock, adze]:
              for name, address in [("eridu", "10.99.0.1"), ("mattock", "10.99.0.2"), ("adze", "10.99.0.3")]:
                  node.wait_until_succeeds(f"ping -c1 -W2 {address}")
                  if node.name != name:
                      node.succeed(f"getent ahostsv4 {name} | grep -q '^{address} '")

      with subtest("what mattock sends to adze goes through eridu"):
          before = received(eridu)
          mattock.succeed("ping -c3 -i0.2 10.99.0.3")
          assert received(eridu) - before >= 3 * 84, (before, received(eridu))
          mattock.succeed("wg show wg0 peers | wc -l | grep -x 2")
          adze.succeed("wg show wg0 peers | wc -l | grep -x 1")

      with subtest("mattock and kiln, on one LAN, reach each other without eridu, and adze reaches kiln through it"):
          adze.wait_until_succeeds("ping -c1 -W2 10.99.0.5")
          eridu.succeed("systemctl stop wireguard-wg0.service")
          mattock.succeed("ping -c3 -i0.2 10.99.0.5")
          kiln.succeed("ping -c3 -i0.2 10.99.0.2")
          adze.fail("ping -c1 -W2 10.99.0.5")
          eridu.succeed("systemctl start wireguard-wg0.service")
          for node in [mattock, adze, kiln]:
              node.wait_until_succeeds("ping -c1 -W2 10.99.0.1")

      with subtest("a preshared key that both ends get stays, over a restart too, and the third machine needs none"):
          eridu.fail("mesh-preshared-key mattock < /dev/null")
          eridu.succeed("wg genpsk > /tmp/shared/key")
          for node, peer in [(eridu, "mattock"), (mattock, "eridu")]:
              node.succeed(f"systemd-run --unit=place --property=StandardInput=file:/tmp/shared/key --property=RemainAfterExit=yes $(command -v mesh-preshared-key) {peer}")
          for node in [eridu, mattock]:
              node.wait_until_succeeds("systemctl show place --property=SubState | grep -x SubState=exited", timeout=300)
              node.succeed("systemctl restart wireguard-wg0.service")
              node.wait_until_succeeds("wg show wg0 preshared-keys | grep -qFf /tmp/shared/key")
          mattock.wait_until_succeeds("ping -c1 -W2 10.99.0.1")
          adze.wait_until_succeeds("ping -c1 -W2 10.99.0.2")
          eridu.succeed("test $(stat -c %a /etc/preshared/*= | sort -u) = 600")

      with subtest("one that only one end gets goes back to the former"):
          status, said = eridu.execute("wg genpsk | mesh-preshared-key mattock 2>&1", timeout=400)
          assert status == 1 and "the former key is back" in said, (status, said)
          eridu.succeed("wg show wg0 preshared-keys | grep -qFf /tmp/shared/key")
          mattock.wait_until_succeeds("ping -c1 -W2 10.99.0.1")

      with subtest("a machine with no public key in the table is no peer"):
          eridu.succeed("wg show wg0 peers | wc -l | grep -x 3")

      with subtest("mesh-status says in one line when each peer last shook hands, which a user without root reads too"):
          age = r"(\d+s ago|\d+min ago|never)"
          eridu.succeed("systemctl start mesh-status.service")
          said = eridu.succeed("su alice -c mesh-status").strip()
          assert re.fullmatch(f"adze {age}, kiln {age}, mattock {age}, ur no key", said), said
          mattock.succeed("systemctl start mesh-status.service")
          assert re.fullmatch(f"eridu {age}, kiln {age}", mattock.succeed("mesh-status").strip())

      with subtest("the hub's sshd answers on wg0 and not on the public address"):
          eridu.wait_for_open_port(22)
          adze.succeed("nc -z -w3 10.99.0.1 22")
          adze.fail(f"nc -z -w3 {eridu_public} 22")

      with subtest("a service on every address of mattock answers on its loopback and to the one machine it is for"):
          mattock.wait_for_open_port(8080)
          mattock.succeed("nc -z -w3 127.0.0.1 8080")
          eridu.succeed("nc -z -w3 10.99.0.2 8080")
          for node in [adze, kiln]:
              node.fail("nc -z -w3 10.99.0.2 8080")

      with subtest("the hub forwards between the machines' sshd"):
          adze.succeed("nc -z -w3 10.99.0.2 22")
          mattock.succeed("nc -z -w3 10.99.0.3 22")

    '';
}
