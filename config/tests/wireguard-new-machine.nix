# nixos/wireguard.nix on a machine that has no public key in the table yet: ur, which makes its own key, and eridu, the hub.
{ pkgs }:
let
  keys = import ./mesh-keys.nix;
  machine =
    { nodes, ... }:
    {
      imports = [ ../nixos/wireguard.nix ];
      networking.wireguardMesh = {
        hosts = {
          eridu = {
            address = "10.99.0.1";
            publicKey = keys.eridu.public;
          };
          adze = {
            address = "10.99.0.3";
            publicKey = keys.adze.public;
          };
          ur = {
            address = "10.99.0.4";
            publicKey = null;
          };
        };
        endpoint = nodes.eridu.networking.primaryIPAddress;
      };
      networking.extraHosts = pkgs.lib.mkForce "";
      environment.systemPackages = [ pkgs.wireguard-tools ];
    };
in
pkgs.testers.runNixOSTest {
  name = "wireguard-new-machine";
  node.specialArgs.agentsHost = "eridu";
  nodes = {
    eridu = {
      imports = [ machine ];
      networking.wireguardMesh.privateKeyFile = "/etc/wg0.key";
      environment.etc."wg0.key" = {
        text = keys.eridu.private;
        mode = "0400";
      };
      networking.nftables.enable = true;
    };
    ur = machine;
  };
  testScript = ''
    start_all()
    for node in [eridu, ur]:
        node.wait_for_unit("wireguard-wg0.service")
    eridu.wait_until_succeeds("wg show wg0 peers | grep .")

    with subtest("it is no peer, and makes its own key"):
        eridu.succeed("wg show wg0 peers | wc -l | grep -x 1")
        ur.succeed("stat -c %a /persist/wireguard/wg0.key | grep -qx '[46]00'")
        assert ur.succeed("wg show wg0 public-key").strip() != ""
        ur.fail("ping -c1 -W2 10.99.0.1")
        eridu.fail("ping -c1 -W2 10.99.0.4")

    with subtest("the key survives a restart of the interface"):
        before = ur.succeed("wg show wg0 public-key")
        ur.succeed("systemctl restart wireguard-wg0.service")
        assert ur.succeed("wg show wg0 public-key") == before
  '';
}
