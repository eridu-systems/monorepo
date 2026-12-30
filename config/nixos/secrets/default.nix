# Secrets that agents have only fakes of: a proxy on the loopback puts a real one in the place of its fake, on the way to the site that it belongs to (./proxy.py). `sudo secret add NAME --site HOST --place 'header Authorization' --for AGENT` gives an agent one.
# What is real is in /data/secrets, the proxy's alone, with the key of the authority that the agents' programs and browsers trust, and nothing else on the machine does.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.secrets;
  state = "/data/secrets";
  runtime = "/run/secrets-proxy";
  certificates = "${runtime}/certificates.pem";
  python = pkgs.python3.withPackages (_: [ (pkgs.python3Packages.toPythonModule pkgs.mitmproxy) ]);
  source = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.fileFilter (file: file.hasExt "py") ./.;
  };
  # A browser has no network but the sockets it is given. The proxy knows its user by whose process this is.
  wayOf = name: "secrets-browser-${name}";
  wayIn = name: "/run/secrets-browser/${name}/proxy.sock";
in
{
  options.services.secrets = {
    port = lib.mkOption {
      type = lib.types.port;
      default = 3129;
    };
    users = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "The agents whose browsers go through the proxy. Their units need `environment` too.";
    };
    environment = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      readOnly = true;
      description = "What takes an agent's programs through the proxy.";
      default = {
        HTTPS_PROXY = "http://127.0.0.1:${toString cfg.port}";
        WSS_PROXY = "http://127.0.0.1:${toString cfg.port}"; # Python's websockets
        NO_PROXY = lib.concatStringsSep "," (
          [
            "localhost"
            "127.0.0.1"
          ]
          ++ cfg.direct
        );
        SECRETS = "http://127.0.0.1:${toString cfg.port}/";
      }
      // lib.genAttrs [
        "CURL_CA_BUNDLE"
        "GIT_SSL_CAINFO"
        "NIX_SSL_CERT_FILE"
        "NODE_EXTRA_CA_CERTS"
        "REQUESTS_CA_BUNDLE"
        "SSL_CERT_FILE"
        "SYSTEM_CERTIFICATE_PATH" # Haskell's
      ] (_: certificates);
    };
    direct = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Hosts that agents go to without the proxy, as it reaches no local network.";
    };
  };

  config = {
    users.users.secrets = {
      isSystemUser = true;
      group = "secrets";
    };
    users.groups.secrets = { };
    # a subvolume, which the snapshots of what is around it leave out (../backup.nix)
    systemd.tmpfiles.rules = [ "v ${state} 0700 secrets secrets -" ];
    environment.systemPackages = [
      (pkgs.writeShellScriptBin "secret" ''exec ${pkgs.python3}/bin/python3 ${source}/secret.py "$@"'')
    ];
    services.computer = lib.genAttrs cfg.users (name: {
      egress = wayIn name;
      authority = "${runtime}/authority.pem";
    });
    systemd.sockets = lib.genAttrs' cfg.users (
      name:
      lib.nameValuePair (wayOf name) {
        wantedBy = [ "sockets.target" ];
        socketConfig = {
          ListenStream = wayIn name;
          SocketUser = name;
          SocketMode = "0600";
        };
      }
    );
    systemd.services = {
      secrets = {
        description = "The proxy that has the agents' secrets";
        wantedBy = [ "multi-user.target" ];
        wants = [ "squid.service" ];
        after = [ "squid.service" ];
        unitConfig.RequiresMountsFor = state;
        environment.PYTHONDONTWRITEBYTECODE = "1";
        serviceConfig = {
          Type = "notify";
          ExecStart = "${python}/bin/python3 ${source}/proxy.py ${toString cfg.port} 127.0.0.1:${toString config.services.squid.proxyPort} ${state} ${runtime} /etc/ssl/certs/ca-certificates.crt";
          Restart = "always";
          User = "secrets";
          UMask = "0077";
          RuntimeDirectory = "secrets-proxy";
          # programs that find no certificates do nothing at all
          RuntimeDirectoryPreserve = true;
          ReadWritePaths = [ state ];
          MemoryMax = "512M";
          # no value on a disk but in its file
          MemorySwapMax = 0;
          LimitCORE = 0;
          IPAddressDeny = "any";
          IPAddressAllow = "localhost";
          CapabilityBoundingSet = "";
          LockPersonality = true;
          NoNewPrivileges = true;
          PrivateDevices = true;
          PrivateTmp = true;
          ProtectClock = true;
          ProtectControlGroups = true;
          ProtectHome = true;
          ProtectHostname = true;
          ProtectKernelLogs = true;
          ProtectKernelModules = true;
          ProtectKernelTunables = true;
          ProtectSystem = "strict";
          RestrictAddressFamilies = [
            "AF_INET"
            "AF_UNIX"
          ];
          RestrictNamespaces = true;
          RestrictRealtime = true;
          SystemCallArchitectures = "native";
        };
      };
    }
    // lib.genAttrs' cfg.users (
      name:
      lib.nameValuePair "computer-browser-${name}" {
        # which makes the authority
        requires = [ "secrets.service" ];
        after = [ "secrets.service" ];
      }
    )
    // lib.genAttrs' cfg.users (
      name:
      lib.nameValuePair (wayOf name) {
        description = "The way of ${name}'s browser to the proxy that has the agents' secrets";
        requires = [ "secrets.service" ];
        after = [ "secrets.service" ];
        serviceConfig = {
          ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd 127.0.0.1:${toString cfg.port}";
          User = name;
          NoNewPrivileges = true;
          PrivateTmp = true;
          ProtectSystem = "strict";
        };
      }
    );
  };
}
