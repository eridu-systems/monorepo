# Direct paths, by Tailscale's hole punching, for the pairs of machines that wireguard.nix sends through eridu. eridu runs Headscale, which
# introduces them, and a relay for where no direct path works. Each machine advertises its mesh address as a route, which wins over
# wg0's while both ends are online, so without Tailscale everything goes through wg0. A machine joins once, with a key from eridu:
#   headscale preauthkeys create --tags tag:HOST | ssh sudoer@HOST sudo mesh-join
{
  config,
  lib,
  pkgs,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  domain = "headscale.${mesh.endpoint}";
  interface = "tailscale0";
  machines = removeAttrs mesh.hosts [ mesh.hub ];
  tag = name: "tag:${name}";

  # Machines on one LAN aren't told of each other: wg0 takes them there without eridu.
  policy = {
    tagOwners = lib.mapAttrs' (name: _: lib.nameValuePair (tag name) [ ]) machines;
    autoApprovers.routes = lib.mapAttrs' (
      name: host: lib.nameValuePair "${host.address}/32" [ (tag name) ]
    ) machines;
    acls = lib.mapAttrsToList (name: host: {
      action = "accept";
      src = [
        (tag name)
        "${host.address}/32"
      ];
      dst = lib.concatLists (
        lib.mapAttrsToList (
          other:
          { address, lanAddress, ... }:
          lib.optionals (other != name && (host.lanAddress == null || lanAddress == null)) [
            "${tag other}:*"
            "${address}/32:*"
          ]
        ) machines
      );
    }) machines;
  };

  join = pkgs.writeShellApplication {
    name = "mesh-join";
    runtimeInputs = [ config.services.tailscale.package ];
    text = ''
      tailscale up --reset --login-server https://${domain} --auth-key "$(tail -n 1)" \
        --accept-routes --advertise-routes ${mesh.address}/32 --snat-subnet-routes=false \
        --netfilter-mode=off --accept-dns=false
    '';
  };
  # connections to the other machines leave from the mesh address, by which those know this one
  source = "POSTROUTING -o ${interface} ! -s ${mesh.address} -j SNAT --to-source ${mesh.address}";
in
{
  options.networking.wireguardMesh.tailnet = lib.mkOption {
    description = "Headscale's own addresses, within 100.64.0.0/10.";
    type = lib.types.str;
    default = "100.99.0.0/24";
  };
  config = lib.mkMerge [
    (lib.mkIf (me == mesh.hub) {
      services.headscale = {
        enable = true;
        port = 8085;
        settings = {
          server_url = "https://${domain}";
          grpc_listen_addr = "127.0.0.1:50443";
          metrics_listen_addr = "";
          log.level = "warn";
          prefixes.v4 = mesh.tailnet;
          prefixes.v6 = "";
          dns.magic_dns = false;
          dns.override_local_dns = false;
          derp.urls = [ ];
          derp.server = {
            enabled = true;
            region_id = 999;
            stun_listen_addr = ":3478";
          };
          policy.path = pkgs.writeText "headscale-policy.json" (builtins.toJSON policy);
        };
      };
      networking.firewall.allowedUDPPorts = [ 3478 ];
      services.nginx.virtualHosts.${domain} = {
        forceSSL = true;
        locations =
          # what the machines use: its API is on the same port
          lib.genAttrs
            [
              "= /key"
              "= /ts2021"
              "= /derp"
              "= /derp/probe"
              "= /derp/latency-check"
            ]
            (_: {
              proxyPass = "http://127.0.0.1:${toString config.services.headscale.port}";
              proxyWebsockets = true;
              extraConfig = ''
                proxy_buffering off;
                proxy_read_timeout 1h;
              '';
            })
          // {
            "/".extraConfig = "return 404;";
          };
      };
    })
    (lib.mkIf (me != mesh.hub) {
      services.tailscale = {
        enable = true;
        interfaceName = interface;
        openFirewall = true;
        disableTaildrop = true;
        disableUpstreamLogging = true;
      };
      environment.systemPackages = [ join ];
      networking.networkmanager.unmanaged = [ "interface-name:${interface}" ];
      networking.wireguardMesh.interfaces = [ interface ];
      networking.firewall = {
        interfaces.${interface} = { inherit (config.networking.firewall.interfaces.wg0) allowedTCPPorts; };
        extraCommands = ''
          iptables -w -t nat -D ${source} 2>/dev/null || true
          iptables -w -t nat -A ${source}
        '';
        extraStopCommands = ''
          iptables -w -t nat -D ${source} 2>/dev/null || true
        '';
      };

      systemd.services.mesh-status = {
        path = [
          config.services.tailscale.package
          pkgs.jq
        ];
        script = lib.mkOrder 1200 ''
          tailscale status --json | jq -r '
            .Peer // {} | .[] | "\(.HostName) " +
              if .Online | not then "offline"
              elif .CurAddr | startswith("${mesh.address}" | sub("[0-9]+$"; "")) then "through ${mesh.hub}"
              elif .CurAddr != "" then "direct"
              elif .Active then "relayed"
              else "idle"
              end' >> ${mesh.statusFile}.new || true
        '';
      };
    })
  ];
}
