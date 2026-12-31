# Browsers of the agents' own, that they use by hand (Merkavah.Computer.Window): for each, a unit of its user's that starts when the agent first asks, ends after ten minutes without use, and keeps the logins in the agent's home. Pages are strangers' code, so it is walled off as ./web-browser.nix is, whose way out it shares.
{
  config,
  lib,
  pkgs,
  merkavah,
  ...
}:
let
  squid = "/run/web-egress/squid.sock";
  # where the browser finds what an agent's unit lets it reach
  firstPort = 20000;
  browser =
    name: agent:
    let
      unit = "computer-browser-${name}";
      profile = "${agent.home}/.local/share/computer";
      ways = lib.imap0 (index: address: {
        inherit address;
        port = toString (firstPort + index);
        unit = "computer-reach-${name}-${toString index}";
        socket = "/run/computer-reach/${name}/${toString index}";
      }) agent.reach;
    in
    {
      systemd.tmpfiles.rules = [
        "d ${agent.home}/.local 0750 ${name} ${name} -"
        "d ${agent.home}/.local/share 0750 ${name} ${name} -"
        "d ${profile} 0700 ${name} ${name} -"
      ];
      systemd.sockets = {
        ${unit} = {
          description = "${name}'s way in to its browser";
          wantedBy = [ "sockets.target" ];
          socketConfig = {
            ListenStream = "/run/computer/${name}/browser.sock";
            SocketUser = name;
            SocketMode = "0600";
          };
        };
      }
      // lib.listToAttrs (
        map (
          way:
          lib.nameValuePair way.unit {
            wantedBy = [ "sockets.target" ];
            socketConfig = {
              ListenStream = way.socket;
              SocketUser = name;
              SocketMode = "0600";
            };
          }
        ) ways
      );
      systemd.services = {
        ${unit} = {
          description = "The browser of ${name}";
          requires = [ "web-egress.service" ];
          after = [ "web-egress.service" ];
          environment.HOME = "/tmp";
          serviceConfig = {
            # Chromium takes no proxy at a Unix socket
            ExecStart = pkgs.writeShellScript unit ''
              socat=${pkgs.socat}/bin/socat
              $socat TCP-LISTEN:3128,bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:${agent.egress} &
              ${lib.optionalString (agent.authority != null) ''
                mkdir -p /tmp/.pki/nssdb
                ${pkgs.nssTools}/bin/certutil -d sql:/tmp/.pki/nssdb -N --empty-password
                ${pkgs.nssTools}/bin/certutil -d sql:/tmp/.pki/nssdb -A -t C,, -n authority -i ${agent.authority}
              ''}
              ${lib.concatMapStrings (way: ''
                $socat TCP-LISTEN:${way.port},bind=127.0.0.1,fork,reuseaddr UNIX-CONNECT:${way.socket} &
              '') ways}
              # WebGL without a graphics card. Chromium calls it unsafe since 137, before which everybody had it: it compiles a page's shaders on the processor.
              exec ${
                lib.getExe merkavah.packages.${pkgs.stdenv.hostPlatform.system}.merkavah-windows
              } browser --profile ${profile} --patience 600 ${lib.getExe pkgs.chromium} -- --password-store=basic --enable-unsafe-swiftshader --proxy-server=http://127.0.0.1:3128 ${
                lib.optionalString (ways != [ ]) (
                  lib.escapeShellArgs [
                    "--proxy-bypass-list=${lib.concatMapStringsSep ";" (way: way.address) ways}"
                    "--host-resolver-rules=${
                      lib.concatMapStringsSep "," (way: "MAP ${way.address} 127.0.0.1:${way.port}") ways
                    }"
                  ]
                )
              }
            '';
            User = name;
            # the browser is asked to end, which is when it writes its logins
            KillMode = "mixed";
            TimeoutStopSec = 15;
            MemoryMax = "2G";
            OOMPolicy = "continue";

            SupplementaryGroups = [ "web-squid" ];
            TemporaryFileSystem = [
              "/data"
              "/run"
              "/var"
            ];
            BindPaths = [ profile ];
            BindReadOnlyPaths = [
              (dirOf agent.egress)
            ]
            ++ lib.optional (agent.authority != null) agent.authority
            ++ map (way: way.socket) ways;
            PrivateNetwork = true;
            # the agent's processes have the same user
            PrivatePIDs = true;
            PrivateTmp = true;
            PrivateDevices = true;
            NoNewPrivileges = true;
            ProtectSystem = "strict";
            ProtectClock = true;
            ProtectControlGroups = true;
            ProtectHome = true;
            ProtectHostname = true;
            ProtectKernelLogs = true;
            ProtectKernelModules = true;
            ProtectKernelTunables = true;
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
      }
      // lib.listToAttrs (
        map (
          way:
          lib.nameValuePair way.unit {
            description = "The way of ${name}'s browser to ${way.address}";
            serviceConfig = {
              ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd ${way.address}";
              DynamicUser = true;
            };
          }
        ) ways
      );
    };
in
{
  options.services.computer = lib.mkOption {
    default = { };
    description = "The agents that have a browser, by their users. An agent finds it by MERKAVAH_COMPUTER=/run/computer/NAME in its unit.";
    type = lib.types.attrsOf (
      lib.types.submodule {
        options = {
          home = lib.mkOption { type = lib.types.path; };
          egress = lib.mkOption {
            type = lib.types.path;
            default = squid;
            description = "The socket of the proxy that is its way out.";
          };
          authority = lib.mkOption {
            type = lib.types.nullOr lib.types.path;
            default = null;
            description = "A certificate authority that it trusts beside the usual ones.";
          };
          reach = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            example = [ "127.0.0.1:8200" ];
            description = "The services on this machine or on local networks that its pages may reach.";
          };
        };
      }
    );
  };
  config.systemd = lib.mkMerge (
    lib.mapAttrsToList (name: agent: (browser name agent).systemd) config.services.computer
  );
}
