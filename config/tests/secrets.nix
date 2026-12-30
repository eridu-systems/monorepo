# VM test of nixos/secrets: two agents, sites that say back what they are sent (./secrets-site.py), and made-up secrets. What needs no network is in ../nixos/secrets/test.
{
  pkgs,
  merkavah,
}:
let
  certificates = pkgs.runCommand "test-certificates" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out && cd $out
    openssl req -x509 -newkey rsa:2048 -nodes -days 36500 -subj "/CN=test authority" -addext keyUsage=critical,keyCertSign -keyout ca.key -out ca.pem
    for site in good bad; do
      openssl req -newkey rsa:2048 -nodes -subj "/CN=$site" -keyout $site.key -out $site.csr
    done
    echo "subjectAltName=DNS:site.test,DNS:other.test,DNS:raw.test" > good.names
    echo "subjectAltName=DNS:elsewhere.test" > bad.names
    for site in good bad; do
      openssl x509 -req -in $site.csr -CA ca.pem -CAkey ca.key -days 36500 -extfile $site.names -out $site.pem
    done
  '';
  python = pkgs.python3.withPackages (packages: [
    packages.aiohttp
    packages.brotli
    packages.cbor2
    packages.requests
  ]);
  httpClient = pkgs.writers.writeHaskellBin "http-client" {
    libraries = [
      pkgs.haskellPackages.bytestring
      pkgs.haskellPackages.http-client
      pkgs.haskellPackages.http-client-tls
    ];
  } ./secrets-http-client.hs;
in
pkgs.testers.runNixOSTest {
  name = "secrets";
  node.specialArgs = { inherit merkavah; };
  nodes.machine =
    { config, lib, ... }:
    {
      imports = [
        ../nixos/web-browser.nix
        ../nixos/computer.nix
        ../nixos/secrets
      ];
      virtualisation.memorySize = 3072;
      documentation.enable = false; # Python's own fails to build
      environment.systemPackages = [
        httpClient
        python
        pkgs.gh
        pkgs.git
      ];
      # the agents' environment, for `runuser` to read
      environment.etc."agent-environment".text = lib.concatStrings (
        lib.mapAttrsToList (name: value: "export ${name}=${value}\n") config.services.secrets.environment
      );
      security.pki.certificateFiles = [ "${certificates}/ca.pem" ];
      networking.hosts = {
        "203.0.113.1" = [
          "site.test"
          "other.test"
        ];
        "203.0.113.2" = [ "bad.test" ];
        "203.0.113.3" = [ "raw.test" ];
        "192.168.1.1" = [ "local.test" ];
        "10.99.0.1" = [ "mesh.test" ];
      };
      users.groups = lib.genAttrs [ "agents" "enki" "ninshubur" ] (_: { });
      users.users = lib.genAttrs [ "enki" "ninshubur" ] (name: {
        isSystemUser = true;
        group = name;
        home = "/data/${name}";
        createHome = true;
      });
      services.computer.enki.home = "/data/enki";
      services.secrets.users = [ "enki" ];
      systemd.services.site = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig.ExecStart = "${python}/bin/python3 ${./secrets-site.py}";
      };
      systemd.services.raw-site = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig.ExecStart = "${python}/bin/python3 ${./secrets-raw-site.py} ${certificates}/good.pem ${certificates}/good.key";
      };
      services.nginx = {
        enable = true;
        defaultListenAddresses = [
          "127.0.0.1"
          "203.0.113.1"
          "203.0.113.2"
          "192.168.1.1"
          "10.99.0.1"
        ];
        virtualHosts =
          let
            site = certificate: {
              onlySSL = true;
              sslCertificate = "${certificates}/${certificate}.pem";
              sslCertificateKey = "${certificates}/${certificate}.key";
              locations."/" = {
                proxyPass = "http://127.0.0.1:9000";
                proxyWebsockets = true;
                extraConfig = ''
                  proxy_buffering off;
                  proxy_request_buffering off;
                  client_max_body_size 0;
                  proxy_set_header X-Protocol $server_protocol;
                  proxy_set_header X-Host $host;
                '';
              };
            };
          in
          {
            "site.test" = site "good" // {
              serverAliases = [ "other.test" ];
              default = true;
            };
            "bad.test" = site "bad";
          };
      };
      systemd.services.addresses = {
        wantedBy = [ "multi-user.target" ];
        before = [
          "nginx.service"
          "raw-site.service"
        ];
        path = [ pkgs.iproute2 ];
        serviceConfig.Type = "oneshot";
        script = "for address in 203.0.113.1 203.0.113.2 203.0.113.3 192.168.1.1 10.99.0.1; do ip address add $address/32 dev lo; done";
      };
    };
  testScript = builtins.readFile ./secrets.py;
}
