# feedback.eridu.systems, where anybody may write to us: a POST of the text to /. ../../nixos/feedback, on the machine with the message board, takes it over the tunnel.
{ config, agentsHost, ... }:
let
  board = config.networking.wireguardMesh.hosts.${agentsHost}.address;
in
{
  # nginx has no rate below one a minute: the most in a day is the service's to keep (../../nixos/feedback/src/Feedback/Report.hs)
  services.nginx.commonHttpConfig = ''
    limit_req_zone $binary_remote_addr zone=feedback_client:1m rate=3r/m;
    limit_req_zone $server_name zone=feedback:32k rate=1r/m;
  '';
  services.nginx.virtualHosts."feedback.eridu.systems" = {
    forceSSL = true;
    useACMEHost = "eridu.foo";
    locations."/".extraConfig = "return 404;";
    locations."= /" = {
      proxyPass = "http://${board}:${toString (import ../../nixos/feedback/port.nix)}";
      extraConfig = ''
        limit_except POST { deny all; }
        limit_req zone=feedback_client burst=2 nodelay;
        limit_req zone=feedback burst=20 nodelay;
        limit_req_status 429;
        client_max_body_size 16k;
        proxy_set_header X-Real-IP $remote_addr;
      '';
    };
  };
}
