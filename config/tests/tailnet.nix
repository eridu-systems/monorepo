# nixos/tailnet.nix beside nixos/wireguard.nix: mattock and ur behind one router, adze behind another, and eridu in public.
{ pkgs }:
let
  inherit (pkgs) lib;
  keys = import ./mesh-keys.nix;
  addresses = {
    eridu = "10.99.0.1";
    mattock = "10.99.0.2";
    adze = "10.99.0.3";
    ur = "10.99.0.4";
  };
  certificate = pkgs.runCommand "certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-384 -nodes -days 36500 \
      -subj /CN=eridu.systems -addext subjectAltName=DNS:headscale.eridu.systems \
      -keyout $out/key.pem -out $out/cert.pem
  '';
  # the test driver's own network would be a way around the routers
  isolated = {
    networking.useDHCP = false;
    networking.interfaces.eth0.useDHCP = lib.mkForce false;
  };
  machine =
    name:
    { nodes, config, ... }:
    {
      imports = [
        ../nixos/wireguard.nix
        ../nixos/tailnet.nix
        isolated
      ];
      networking.wireguardMesh = {
        hosts = lib.mapAttrs (host: address: {
          inherit address;
          publicKey = keys.${host}.public;
          lanAddress =
            if host == "mattock" || host == "ur" then nodes.${host}.networking.primaryIPAddress else null;
        }) addresses;
        privateKeyFile = "/etc/wg0.key";
        hostKeys = { };
      };
      environment.etc."wg0.key" = {
        text = keys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = lib.mkForce "${nodes.eridu.networking.primaryIPAddress} eridu.systems headscale.eridu.systems";
      security.pki.certificateFiles = [ "${certificate}/cert.pem" ];
    };
  behind = router: vlan: { nodes, ... }: {
    virtualisation.vlans = [ vlan ];
    networking.defaultGateway = {
      address = (builtins.head nodes.${router}.networking.interfaces.eth2.ipv4.addresses).address;
      interface = "eth1";
    };
  };
  # what listens on every address
  listener = port: {
    systemd.services."listener-${toString port}" = {
      wantedBy = [ "multi-user.target" ];
      serviceConfig.ExecStart = "${pkgs.netcat-openbsd}/bin/nc -lk -p ${toString port}";
    };
  };
  router = vlan: {
    imports = [ isolated ];
    virtualisation.vlans = [
      1
      vlan
    ];
    networking.nat = {
      enable = true;
      externalInterface = "eth1";
      internalInterfaces = [ "eth2" ];
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "tailnet";
  nodes = {
    eridu = {
      imports = [ (machine "eridu") ];
      networking.nftables.enable = true;
      networking.firewall.allowedTCPPorts = [ 443 ];
      services.nginx.enable = true;
      services.nginx.virtualHosts."headscale.eridu.systems" = {
        sslCertificate = "${certificate}/cert.pem";
        sslCertificateKey = "${certificate}/key.pem";
      };
    };
    home = router 2;
    away = router 3;
    mattock = {
      imports = [
        (machine "mattock")
        (behind "home" 2)
        (listener 8080)
        (listener 9999)
      ];
      networking.wireguardMesh.tcpPortsFrom.adze = [ 8080 ];
    };
    ur.imports = [
      (machine "ur")
      (behind "home" 2)
    ];
    adze.imports = [
      (machine "adze")
      (behind "away" 3)
    ];
  };
  testScript =
    { nodes, ... }:
    ''
      import json

      addresses = json.loads('${builtins.toJSON addresses}')
      home_address = "${nodes.home.networking.primaryIPAddress}"

      def ping(node, other):
          return f"ping -c1 -W2 {addresses[other.name]}"

      def reach(*pairs):
          for a, b in pairs:
              a.wait_until_succeeds(ping(a, b), timeout=60)
              b.wait_until_succeeds(ping(b, a), timeout=60)
              a.succeed(f"ping -c5 -i0.2 -W2 {addresses[b.name]}")

      def route(node, other):
          return node.succeed(f"ip route get {addresses[other.name]}").split(" dev ")[1].split()[0]

      def path(node, other):
          """what mesh-status says of the other after a ping"""
          node.sleep(3)  # systemd refuses a sixth start within ten seconds
          node.execute(ping(node, other))
          node.succeed("systemctl start mesh-status.service")
          said = node.succeed("mesh-status").strip().split(", ")
          return [line.removeprefix(other.name + " ") for line in said if line.startswith(other.name + " ")]

      def wait_for_path(node, other, wanted):
          def there(last):
              found = path(node, other)
              if last:
                  print(found, node.execute("tailscale status")[1])
              return wanted in found
          retry(there, timeout_seconds=180)

      def on_star(node, other):
          def there(_):
              return route(node, other) == "wg0" and route(other, node) == "wg0"
          retry(there, timeout_seconds=60)
          reach((node, other))

      def key(name):
          return eridu.succeed(f"headscale preauthkeys create --tags tag:{name}").strip().splitlines()[-1]

      def join(node, name=None):
          node.succeed(f"echo {key(name or node.name)} | timeout 60 mesh-join")

      def routes():
          return json.loads(eridu.succeed("headscale nodes list -o json"))

      everyone = [(mattock, adze), (ur, adze), (mattock, ur), (mattock, eridu), (ur, eridu), (adze, eridu)]

      start_all()
      for node in [mattock, ur, adze]:
          node.wait_for_unit("tailscaled.service")
      # far from the others, as it is: Tailscale looks for nothing better than a path of under 5 ms
      eridu.succeed("${pkgs.iproute2}/bin/tc qdisc add dev eth1 root netem delay 40ms")
      eridu.wait_for_open_port(443)
      eridu.wait_until_succeeds("headscale health")

      with subtest("before anyone joins, everything goes through wg0"):
          reach(*everyone)
          assert route(mattock, adze) == "wg0"

      with subtest("from outside, only what the machines use of Headscale answers"):
          curl = "curl -s -o /dev/null -w '%{http_code}' https://headscale.eridu.systems"
          assert adze.succeed(f"{curl}/key?v=130") == "200"
          for page in ["/", "/api/v1/node", "/health", "/swagger", "/metrics"]:
              assert adze.succeed(curl + page) == "404", page
          listening = eridu.succeed("ss -Hltnp | grep headscale").splitlines()
          assert listening and all(line.split()[3].startswith("127.0.0.1:") for line in listening), listening

      with subtest("a machine can't take another's address"):
          join(adze, "ur")
          [node] = routes()
          print(node)
          assert not node.get("approved_routes"), node
          reach(*everyone)
          adze.succeed("tailscale logout")
          eridu.succeed(f"headscale nodes delete --force -i {node['id']}")

      with subtest("while only one end has joined, everything goes on through wg0"):
          join(mattock)
          reach(*everyone)
          assert route(mattock, adze) == "wg0"

      with subtest("adze reaches mattock and ur directly, through both routers"):
          join(ur)
          join(adze)
          for node in [mattock, ur]:
              wait_for_path(adze, node, "direct")
              wait_for_path(node, adze, "direct")
              assert route(adze, node) == route(node, adze) == "tailscale0"
          reach(*everyone)
          eridu.succeed("systemctl stop wireguard-wg0.service")
          reach((mattock, adze), (ur, adze), (mattock, ur))
          eridu.succeed("systemctl start wireguard-wg0.service")
          reach(*everyone)

      with subtest("mattock and ur stay on their LAN's wg0"):
          assert route(mattock, ur) == route(ur, mattock) == "wg0"
          assert " ur " not in mattock.succeed("tailscale status")

      with subtest("the firewall knows the machines by their mesh addresses, and opens what it does on wg0"):
          for port in [8080, 9999]:
              mattock.wait_for_open_port(port)
          adze.succeed("nc -z -w3 10.99.0.2 8080")
          adze.fail("nc -z -w3 10.99.0.2 9999")
          adze.fail("nc -z -w3 100.99.0.1 9999")
          for node in [ur, eridu]:
              node.fail("nc -z -w3 10.99.0.2 8080")

      with subtest("with tailscale down on one end, through wg0"):
          adze.succeed("tailscale down")
          on_star(adze, mattock)
          adze.succeed("nc -z -w3 10.99.0.2 8080")
          adze.succeed("tailscale up")
          wait_for_path(adze, mattock, "direct")

      with subtest("with tailscaled crashed on one end, through wg0"):
          adze.succeed("mkdir -p /run/systemd/system/tailscaled.service.d", "printf '[Service]\\nRestart=no\\n' > /run/systemd/system/tailscaled.service.d/crash.conf", "systemctl daemon-reload")
          adze.succeed("systemctl kill -s KILL tailscaled.service")
          on_star(adze, mattock)
          adze.succeed("rm /run/systemd/system/tailscaled.service.d/crash.conf", "systemctl daemon-reload", "systemctl start tailscaled.service")
          wait_for_path(adze, mattock, "direct")

      with subtest("with Headscale down, wg0 and the direct paths stay"):
          eridu.succeed("systemctl stop headscale.service")
          reach(*everyone)
          mattock.sleep(60)
          reach(*everyone)
          adze.succeed("tailscale down")
          # mattock learns only from Headscale that adze has gone
          mattock.succeed("tailscale down")
          on_star(adze, mattock)
          eridu.succeed("systemctl start headscale.service")
          for node in [adze, mattock]:
              node.succeed("tailscale up")
          wait_for_path(adze, mattock, "direct")

      with subtest("where no direct path works, through eridu, and by its relay if adze's network passes no UDP"):
          away.succeed(f"iptables -I FORWARD -p udp -d {home_address} -j DROP", f"iptables -I FORWARD -p udp -s {home_address} -j DROP")
          away.succeed("iptables -t raw -I PREROUTING -p udp -s " + home_address + " -j DROP")
          wait_for_path(adze, mattock, "through eridu")
          reach((adze, mattock))
          away.succeed("iptables -I FORWARD -p udp -j DROP")
          adze.wait_until_fails(ping(adze, eridu))
          wait_for_path(adze, mattock, "relayed")
          reach((adze, mattock))

      with subtest("and directly again once it does"):
          away.succeed("iptables -D FORWARD -p udp -j DROP", f"iptables -D FORWARD -p udp -s {home_address} -j DROP", f"iptables -D FORWARD -p udp -d {home_address} -j DROP")
          away.succeed("iptables -t raw -D PREROUTING -p udp -s " + home_address + " -j DROP")
          wait_for_path(adze, mattock, "direct")
          reach(*everyone)

      with subtest("a reboot needs no new key"):
          adze.shutdown()
          adze.start()
          wait_for_path(adze, mattock, "direct")
    '';
}
