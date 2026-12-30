# What a stranger posts to eridu's nginx (hosts/eridu/feedback.nix) is on ur's message board (nixos/feedback), and who takes it there can do nothing else to the board.
{
  pkgs,
  kushim,
  merkavah,
}:
let
  certificate = pkgs.runCommand "certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey rsa:2048 -nodes -days 36500 -subj /CN=feedback.eridu.systems -keyout $out/key.pem -out $out/cert.pem
  '';
  machine =
    { config, lib, ... }:
    {
      options.networking.wireguardMesh = {
        address = lib.mkOption { default = config.networking.primaryIPAddress; };
        hosts = lib.mkOption { default.ur.address = "192.168.1.2"; };
        tcpPortsFrom = lib.mkOption { };
      };
      config.networking.firewall.enable = false;
    };
in
pkgs.testers.runNixOSTest {
  name = "feedback";
  node.specialArgs = {
    inherit kushim merkavah;
    agentsHost = "ur";
  };
  defaults = ../../nix/vm-store.nix;
  nodes.eridu =
    { lib, ... }:
    {
      imports = [
        machine
        ../hosts/eridu/feedback.nix
      ];
      services.nginx.enable = true;
      services.nginx.virtualHosts."feedback.eridu.systems" = {
        useACMEHost = lib.mkForce null;
        sslCertificate = "${certificate}/cert.pem";
        sslCertificateKey = "${certificate}/key.pem";
      };
    };
  nodes.ur =
    { lib, ... }:
    {
      imports = [
        machine
        ../nixos/board.nix
        ../nixos/feedback
      ];
      options.services.ledgerCopies = lib.mkOption { };
      config = {
        services.board.guests = "/etc/guests";
        environment.etc.guests.text = "";
        environment.systemPackages = [ pkgs.sqlite ];
        users.users.ada.isNormalUser = true;
        networking.hosts."192.168.1.1" = [ "feedback.eridu.systems" ];
      };
    };
  testScript = ''
    start_all()
    eridu.wait_for_unit("nginx.service")
    ur.wait_for_unit("board.service")
    ur.wait_for_unit("feedback.service")
    ur.wait_for_open_port(${toString (import ../nixos/feedback/port.nix)}, "192.168.1.2")
    ur.wait_until_succeeds("test -e /data/board/ledger.db")
    url = "https://feedback.eridu.systems/"

    def curl(arguments):
        return ur.succeed(f"curl -sk -o /dev/null -w '%{{http_code}}' {arguments}")

    def board():
        return ur.succeed("sqlite3 /data/board/ledger.db .dump")

    with subtest("other requests stop at nginx"):
        assert curl(url) == "403"
        assert curl(f"-d goat {url}board") == "404"
        ur.succeed("head -c 20000 /dev/zero | tr '\\0' a > /tmp/long")
        assert curl(f"--data-binary @/tmp/long {url}") == "413"

    with subtest("a report is on the board, by a stranger"):
        assert curl(f"-A merkavah/0.1.0 -H 'By: Patricia' -d 'nine sacks for @Patricia' {url}") == "200"
        assert "nine sacks for ＠Patricia" in board()
        assert "a stranger" in board()

    with subtest("one address can't send many, whatever it says it is"):
        codes = [curl(f"-H 'X-Real-IP: 192.0.2.{end}' -d goat {url}") for end in range(5)]
        assert codes[-1] == "429", codes

    with subtest("the service that hears strangers can't open the board, and only it hands reports on"):
        ur.fail("runuser -u feedback -- cat /data/board/ledger.db")
        pid = ur.succeed("systemctl show -P MainPID feedback.service").strip()
        assert ur.succeed(f"stat -c %U /proc/{pid}").strip() == "feedback"
        ur.succeed("runuser -u feedback -- test -w /run/feedback-append.socket")
        ur.fail("runuser -u ada -- test -w /run/feedback-append.socket")

    with subtest("a stranger doesn't start a board that was stopped, and is heard again once it runs"):
        ur.succeed("systemctl stop board.service")
        ur.sleep(61)
        assert curl(f"-d goat {url}") == "500"
        ur.fail("systemctl is-active board.service")
        ur.succeed("systemctl start board.service")
        ur.wait_until_succeeds(f"curl -skf -d 'a late goat' {url}", timeout=120)
        assert "a late goat" in board()
  '';
}
