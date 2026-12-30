# the operator's ssh from adze to mattock: over the mesh, or through eridu's stunnel on a network that passes no WireGuard.
# A stranger's failed logins there don't shut the operator out.
# `openssh` looks for the key in the home of `username`.
{
  pkgs,
  openssh,
  username,
}:
let
  inherit (import ./login-keys.nix { inherit pkgs; }) loginKeys;
  keys = import ./mesh-keys.nix;
  sshKey =
    name:
    pkgs.runCommand "ssh-key-${name}" { nativeBuildInputs = [ pkgs.openssh ]; } ''
      mkdir $out
      ssh-keygen -q -t mldsa44-ed25519 -N "" -C ${name} -f $out/key
    '';
  userKey = sshKey username;
  hostKey = sshKey "host";
  certificate = pkgs.runCommand "certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-384 -nodes -days 36500 \
      -subj /CN=eridu.systems -addext subjectAltName=DNS:eridu.systems \
      -keyout $out/key.pem -out $out/cert.pem
  '';
  machine =
    name:
    { nodes, ... }:
    {
      imports = [ ../nixos/wireguard.nix ];
      networking.wireguardMesh = {
        hosts =
          pkgs.lib.mapAttrs
            (host: address: {
              inherit address;
              publicKey = keys.${host}.public;
            })
            {
              eridu = "10.99.0.1";
              mattock = "10.99.0.2";
              adze = "10.99.0.3";
              ur = "10.99.0.4";
            };
        endpoint = nodes.eridu.networking.primaryIPAddress;
        privateKeyFile = "/etc/wg0.key";
        hostKeys = { };
      };
      environment.etc."wg0.key" = {
        text = keys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = pkgs.lib.mkForce "";
      users.users.${username}.isNormalUser = true;
    };
  server = name: {
    imports = [ (machine name) ];
    environment.etc."ssh/host_key" = {
      source = "${hostKey}/key";
      mode = "0400";
    };
    services.openssh = {
      enable = true;
      openFirewall = false;
      hostKeys = [
        {
          path = "/etc/ssh/host_key";
          type = "mldsa44-ed25519";
        }
      ];
    };
    users.users.${username}.openssh.authorizedKeys.keyFiles = [ "${userKey}/key.pub" ];
  };
in
pkgs.testers.runNixOSTest {
  name = "ssh-jump";
  node.specialArgs = {
    inherit loginKeys;
    agentsHost = "ur";
  };
  nodes = {
    eridu = {
      imports = [
        (server "eridu")
        ../nixos/logins.nix
      ];
      services.openssh.settings.PasswordAuthentication = false;
      networking.nftables.enable = true;
      networking.firewall.allowedTCPPorts = [ 1025 ];
      services.stunnel = {
        enable = true;
        user = "root";
        group = "root";
        servers.ssh = {
          accept = 1025;
          connect = 22;
          cert = "${certificate}/cert.pem";
          key = "${certificate}/key.pem";
        };
      };
    };
    mattock = server "mattock";
    adze =
      { nodes, ... }:
      {
        imports = [ (machine "adze") ];
        networking.hosts.${nodes.eridu.networking.primaryIPAddress} = [ "eridu.systems" ];
        security.pki.certificateFiles = [ "${certificate}/cert.pem" ];
        programs.ssh.knownHosts.servers = {
          hostNames = [
            "eridu.systems"
            "mattock"
          ];
          publicKeyFile = "${hostKey}/key.pub";
        };
      };
  };
  testScript = ''
    start_all()
    eridu.wait_for_open_port(1025)
    mattock.wait_for_unit("sshd.service")
    adze.wait_for_unit("multi-user.target")
    adze.succeed(
        "install -d -m 700 -o ${username} /home/${username}/.ssh",
        "install -m 600 -o ${username} ${userKey}/key /home/${username}/.ssh/id_mldsa44_ed25519",
    )

    def source():
        """the address that mattock sees the login come from"""
        return adze.succeed("su ${username} -c '${openssh}/bin/ssh -o BatchMode=yes mattock printenv SSH_CONNECTION'").split()[0]

    with subtest("over the mesh when it is up"):
        for node in [mattock, adze]:
            node.wait_until_succeeds("ping -c1 -W2 10.99.0.1")
        assert source() == "10.99.0.3"

    with subtest("through eridu's stunnel when WireGuard's replies don't arrive"):
        adze.succeed("iptables -I INPUT -p udp --sport 443 -j DROP")
        adze.fail("ping -c1 -W2 10.99.0.2")
        assert source() == "10.99.0.1"

    with subtest("through the stunnel still, after many failed logins there"):
        adze.succeed("ssh-keygen -q -t ed25519 -N ''' -f /root/stranger")
        tunnel = "-F none -o ProxyCommand='${pkgs.openssl}/bin/openssl s_client -quiet -verify_quiet -connect eridu.systems:1025'"
        for _ in range(30):
            status, said = adze.execute(f"ssh {tunnel} -o BatchMode=yes -o StrictHostKeyChecking=no -i /root/stranger root@eridu.systems true 2>&1")
            assert status == 255, said
        assert "Permission denied" in said, said
        assert source() == "10.99.0.1"
        adze.succeed("su ${username} -c '${openssh}/bin/ssh -o BatchMode=yes eridu.systems true'")

    with subtest("over the mesh again once they do"):
        adze.succeed("iptables -D INPUT -p udp --sport 443 -j DROP")
        adze.wait_until_succeeds("ping -c1 -W2 10.99.0.2")
        assert source() == "10.99.0.3"
  '';
}
