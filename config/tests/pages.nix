# What ur puts at eridu's nginx (hosts/eridu/pages) is there for everyone to read, and nobody else puts or deletes anything.
{ pkgs }:
let
  certificate = pkgs.runCommand "certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey rsa:2048 -nodes -days 36500 -subj /CN=pages.eridu.systems -keyout $out/key.pem -out $out/cert.pem
  '';
  client.networking.hosts."192.168.1.1" = [ "pages.eridu.systems" ];
in
pkgs.testers.runNixOSTest {
  name = "pages";
  node.specialArgs.agentsHost = "ur";
  defaults = ../../nix/vm-store.nix;
  nodes.eridu =
    { config, lib, ... }:
    {
      imports = [ ../hosts/eridu/pages ];
      options.networking.wireguardMesh = {
        address = lib.mkOption { default = config.networking.primaryIPAddress; };
        hosts = lib.mkOption { default.ur.address = "192.168.1.3"; };
      };
      config = {
        networking.firewall.enable = false;
        services.nginx.enable = true;
        services.nginx.virtualHosts."pages.eridu.systems" = {
          useACMEHost = lib.mkForce null;
          sslCertificate = "${certificate}/cert.pem";
          sslCertificateKey = "${certificate}/key.pem";
        };
      };
    };
  nodes.stranger = client;
  nodes.ur = client;
  testScript = ''
    start_all()
    eridu.wait_for_unit("nginx.service")
    eridu.wait_for_open_port(7265, "192.168.1.1")
    page = "0b9f6c1e-5d1a-4c3e-9a57-2f0e8d7c6b5a"
    version = f"{page}/{'a' * 64}.html"
    public = "https://pages.eridu.systems"
    uploads = "http://192.168.1.1:7265"

    def status(machine, arguments):
        return machine.succeed(f"curl -sk -o /dev/null -w '%{{http_code}}' {arguments}")

    with subtest("ur puts a page, which a stranger reads"):
        assert status(ur, f"-X PUT -d goat {uploads}/{version}") == "201"
        assert status(ur, f"-X PUT -d sacks {uploads}/{page}/versions.json") == "201"
        assert stranger.succeed(f"curl -skf {public}/{version}") == "goat"
        assert "<iframe" in stranger.succeed(f"curl -skf {public}/{page}")
        headers = stranger.succeed(f"curl -skI {public}/{version}").lower()
        for header in ["content-type: text/html", "content-security-policy: sandbox allow-scripts", "referrer-policy: no-referrer", "x-robots-tag: noindex"]:
            assert header in headers, headers
        assert "allow-same-origin" not in headers

    with subtest("what hasn't changed isn't sent again"):
        url = f"{public}/{page}/versions.json"
        stranger.succeed(f"curl -skf --etag-save /tmp/etag {url}")
        assert status(stranger, f"--etag-compare /tmp/etag {url}") == "304"

    with subtest("nothing lists the pages"):
        for path in ["", f"{page}/"]:
            assert status(stranger, f"{public}/{path}") == "404"

    with subtest("a stranger puts and deletes nothing"):
        for method in ["PUT", "DELETE"]:
            assert status(stranger, f"-X {method} -d goose {uploads}/{version}") == "403"
            assert status(stranger, f"-X {method} -d goose {public}/{version}") == "405"
        assert stranger.succeed(f"curl -skf {public}/{version}") == "goat"

    with subtest("ur puts nothing that isn't a page's"):
        assert status(ur, f"-X PUT -d goat {uploads}/index.html") == "404"

    with subtest("ur takes the page back"):
        assert status(ur, f"-X DELETE {uploads}/{page}/") == "204"
        assert status(stranger, f"{public}/{version}") == "404"
        eridu.succeed("test -z \"$(ls /data/pages)\"")
  '';
}
