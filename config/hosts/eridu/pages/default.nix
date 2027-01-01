# pages.eridu.systems: web pages that agents send (merkavah/src/Merkavah/Artifact.hs). To everyone it only serves files, and the agents' machine puts and deletes them over the tunnel.
{ config, agentsHost, ... }:
let
  mesh = config.networking.wireguardMesh;
  root = "/data/pages";
  port = import ./port.nix;
  page = "[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}";
  version = "[0-9a-f]{64}[.]html";
  # a location with an add_header has none of those outside it
  headers = contentPolicy: ''
    charset utf-8;
    add_header Strict-Transport-Security "max-age=63072000; includeSubDomains" always;
    add_header Content-Security-Policy "${contentPolicy}" always;
    add_header Referrer-Policy no-referrer always;
    add_header X-Robots-Tag noindex always;
    add_header X-Content-Type-Options nosniff always;
    add_header Cache-Control no-cache always;
  '';
in
{
  services.nginx.virtualHosts."pages.eridu.systems" = {
    forceSSL = true;
    useACMEHost = "eridu.foo";
    inherit root;
    locations."/".extraConfig = "return 404;";
    # the newest version in a frame, with a choice of the others
    locations."~ \"^/${page}$\"" = {
      alias = "${./page.html}";
      extraConfig =
        "default_type text/html;"
        + headers "default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; connect-src 'self'; frame-src 'self'; frame-ancestors 'none'; base-uri 'none'";
    };
    locations."~ \"^/${page}/versions[.]json$\"".extraConfig = headers "default-src 'none'";
    # an origin of its own, which can read nothing of any site's
    locations."~ \"^/${page}/${version}$\"".extraConfig =
      headers "sandbox allow-scripts allow-forms allow-modals allow-downloads allow-popups allow-popups-to-escape-sandbox";
  };

  services.nginx.virtualHosts.pages-uploads = {
    listen = [
      {
        addr = mesh.address;
        inherit port;
      }
    ];
    inherit root;
    extraConfig = ''
      allow ${mesh.hosts.${agentsHost}.address};
      deny all;
    '';
    locations."/".extraConfig = "return 404;";
    locations."~ \"^/${page}/(${version}|versions[.]json)?$\"".extraConfig = ''
      dav_methods PUT DELETE;
      create_full_put_path on;
      client_max_body_size 50m;
    '';
  };
  networking.firewall.interfaces.wg0.allowedTCPPorts = [ port ];
  # nginx starts before the tunnel is there
  boot.kernel.sysctl."net.ipv4.ip_nonlocal_bind" = 1;
  systemd.services.nginx.serviceConfig.ReadWritePaths = [ root ];
  systemd.tmpfiles.rules = [
    "d ${root} 0750 ${config.services.nginx.user} ${config.services.nginx.group} -"
  ];
}
