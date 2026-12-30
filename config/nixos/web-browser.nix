# web-browser, which draws the pages that agents' `fetch` gets nothing of itself, walled off from the host's loopback and local networks, which agents never reach. Its browser
# runs strangers' scripts and fetches whatever agents ask it to, redirects and a page's own requests included, so it runs in a network namespace of its own, whose way out is squid, which
# refuses those destinations once it has resolved them, and whose way in is a socket that systemd passes it.
{
  config,
  lib,
  pkgs,
  merkavah,
  ...
}:
let
  squidPort = 3128;
  egressSocket = "/run/web-egress/squid.sock";
in
{
  options.eridu.web.browser = lib.mkOption {
    description = "The agents' way in to web-browser, a Unix socket.";
    type = lib.types.str;
    default = "/run/web-browser/browser.sock";
    readOnly = true;
  };

  config = {
    systemd.sockets.web-browser = {
      description = "The agents' way in to web-browser";
      wantedBy = [ "sockets.target" ];
      socketConfig = {
        ListenStream = config.eridu.web.browser;
        SocketGroup = "agents";
        SocketMode = "0660";
      };
    };

    systemd.services.web-browser = {
      description = "Pages as Chromium draws them";
      requires = [ "web-egress.service" ];
      after = [ "web-egress.service" ];
      environment.HOME = "/tmp";
      serviceConfig = {
        # Chromium takes no proxy at a Unix socket
        ExecStart = pkgs.writeShellScript "web-browser" ''
          ${pkgs.socat}/bin/socat TCP-LISTEN:${toString squidPort},bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:${egressSocket} &
          exec ${
            lib.getExe merkavah.packages.${pkgs.stdenv.hostPlatform.system}.merkavah-windows
          } pages ${lib.getExe pkgs.chromium} -- --proxy-server=http://127.0.0.1:${toString squidPort}
        '';
        Restart = "on-failure";
        # each page has a Chromium of its own, of some 0.5 GB, and Reddit's and X's pages of the last hour are kept: past this the kernel ends one, and the others go on
        MemoryMax = "3G";
        OOMPolicy = "continue";

        DynamicUser = true;
        # the egress socket is the group's
        SupplementaryGroups = [ "web-squid" ];
        InaccessiblePaths = [
          "-/data"
          "-/var/lib"
        ];
        PrivateNetwork = true;
        PrivateDevices = true;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHome = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelModules = true;
        ProtectKernelTunables = true;
        ProtectProc = "invisible";
        CapabilityBoundingSet = "";
        LockPersonality = true;
        RestrictRealtime = true;
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_NETLINK"
          "AF_UNIX"
        ];
        # Chromium's own sandbox is made of these
        RestrictNamespaces = [
          "net"
          "pid"
          "user"
        ];
        SystemCallArchitectures = "native";
      };
    };

    # a NoNetwork agent sees /run: only web-browser may reach squid through this
    users.groups.web-squid = { };
    systemd.services.web-egress = {
      description = "web-browser's way out, to squid";
      after = [ "squid.service" ];
      serviceConfig = {
        ExecStart = "${pkgs.socat}/bin/socat UNIX-LISTEN:${egressSocket},fork,mode=0660 TCP:127.0.0.1:${toString squidPort}";
        DynamicUser = true;
        Group = "web-squid";
        RuntimeDirectory = "web-egress";
      };
    };

    services.squid = {
      enable = true;
      proxyAddress = "127.0.0.1";
      proxyPort = squidPort;
      # after the default's `http_access deny to_localhost`
      extraConfig = ''
        acl to_local_networks dst 0.0.0.0/8 10.0.0.0/8 100.64.0.0/10 169.254.0.0/16 172.16.0.0/12 192.168.0.0/16 fc00::/7 fe80::/10
        http_access deny to_local_networks
      '';
    };
  };
}
