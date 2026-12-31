# A star of WireGuard tunnels, with eridu, the one machine with a public address, as the hub. Every other machine has
# eridu as a peer, with the whole subnet routed through it, and eridu forwards between them, but between the
# mesh's own addresses alone. Machines with a `lanAddress` are each other's peers too, and don't go through eridu. Each machine opens what it serves on wg0 only (the firewall's wg0 rules, and sources
# restricted to one machine for what only that one needs); the one public port is eridu's UDP one. A roaming machine needs
# only persistentKeepalive: eridu follows the source address of its packets.
#
# A preshared key keeps a pair's traffic secret even if elliptic curves are broken. It is placed on both ends at once:
#   wg genpsk | tee >(ssh sudoer@A sudo mesh-preshared-key B) | ssh sudoer@B sudo mesh-preshared-key A
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.networking.wireguardMesh;
  me = config.networking.hostName;
  isHub = me == cfg.hub;
  others = lib.filterAttrs (name: host: name != me && host.publicKey != null) cfg.hosts;
  onLAN = cfg.hosts.${me}.lanAddress != null;
  peers =
    if isHub then
      others
    else
      lib.filterAttrs (name: host: name == cfg.hub || (onLAN && host.lanAddress != null)) others;
  # Empty until a key is placed, which is none to wg. It is named by the peer's public key, so a machine that is
  # installed anew starts without one on both ends.
  presharedKeyFile =
    host: "${cfg.presharedKeyDirectory}/${lib.replaceStrings [ "/" ] [ "_" ] host.publicKey}";
  # The key is kept once a handshake succeeds with it, so one that is only on this end doesn't cut the peer off. The
  # session that is under way outlives the change, and WireGuard replaces it after two minutes.
  placePresharedKey = pkgs.writeShellApplication {
    name = "mesh-preshared-key";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.gawk
      pkgs.wireguard-tools
    ];
    text = ''
      usage() {
        echo "usage: mesh-preshared-key ${lib.concatStringsSep "|" (lib.attrNames peers)}, with a key of wg genpsk as its input" >&2
        exit 2
      }
      case ''${1-} in
        ${lib.concatStrings (
          lib.mapAttrsToList (name: host: ''
            ${name}) peer=${host.publicKey} file=${presharedKeyFile host} ;;
          '') peers
        )}
        *) usage ;;
      esac
      handshake() { wg show wg0 latest-handshakes | awk -v peer="$peer" '$1 == peer { print $2 }'; }

      # the connection that this runs in may end
      trap "" HUP PIPE
      umask 077
      cat >"$file.new"
      [ -s "$file.new" ] || usage
      wg set wg0 peer "$peer" preshared-key "$file.new"
      changed=$(date +%s)
      until [ "$(handshake)" -gt "$changed" ]; do
        if [ $(($(date +%s) - changed)) -ge 240 ]; then
          wg set wg0 peer "$peer" preshared-key "$file"
          rm "$file.new"
          echo "no handshake with $1 in 4 minutes, so the former key is back" >&2
          exit 1
        fi
        sleep 1
      done
      mv "$file.new" "$file"
      echo "$1 shook hands with the new key"
    '';
  };
  keyless = lib.filterAttrs (name: host: isHub && name != me && host.publicKey == null) cfg.hosts;
  meshStatus = pkgs.writeShellApplication {
    name = "mesh-status";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      now=$(date +%s)
      line=
      while read -r name epoch; do
        case $epoch in
          nokey) age="no key" ;;
          0) age=never ;;
          [!0-9]*) age=$epoch ;;
          *)
            seconds=$((now - epoch))
            if [ "$seconds" -lt 120 ]; then age="$seconds""s ago"
            elif [ "$seconds" -lt 7200 ]; then age="$((seconds / 60))min ago"
            else age="$((seconds / 3600))h ago"
            fi
            ;;
        esac
        line="$line''${line:+, }$name $age"
      done < ${cfg.statusFile}
      echo "$line"
    '';
  };
in
{
  options.networking.wireguardMesh = {
    hosts = lib.mkOption {
      description = "The machines of the mesh by hostname, with their address and, once known, their public key.";
      type = lib.types.attrsOf (
        lib.types.submodule {
          options = {
            address = lib.mkOption { type = lib.types.str; };
            publicKey = lib.mkOption { type = lib.types.nullOr lib.types.str; };
            lanAddress = lib.mkOption {
              description = "Its fixed address on the LAN whose machines are each other's peers.";
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
          };
        }
      );
    };
    hub = lib.mkOption {
      type = lib.types.str;
      default = "eridu";
    };
    subnet = lib.mkOption {
      type = lib.types.str;
      default = "10.99.0.0/24";
    };
    # eridu serves it on a port that networks which drop everything else usually pass
    port = lib.mkOption {
      type = lib.types.port;
      default = 443;
    };
    endpoint = lib.mkOption {
      description = "Where the hub is reached from outside.";
      type = lib.types.str;
      default = "eridu.systems";
    };
    privateKeyFile = lib.mkOption {
      type = lib.types.path;
      default = if isHub then "/data/wireguard/wg0.key" else "/persist/wireguard/wg0.key";
    };
    presharedKeyDirectory = lib.mkOption {
      type = lib.types.path;
      default = "${builtins.dirOf cfg.privateKeyFile}/preshared";
    };
    hostKeys = lib.mkOption {
      description = "The machines' public ssh host keys, which they also log in to each other with.";
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.str);
      default = { };
    };
    hostKey = lib.mkOption {
      description = "The one of each machine's `hostKeys` that the others know it by and let in: the ML-DSA one, if it has one.";
      type = lib.types.attrsOf lib.types.str;
      readOnly = true;
      default = lib.mapAttrs (_: keys: keys.mldsa44-ed25519 or keys.ed25519) cfg.hostKeys;
    };
    loginKeyFile = lib.mkOption {
      description = "The private ssh host key that this machine logs in to the others with: the ML-DSA one, once `hostKeys` has its public half.";
      type = lib.types.str;
      readOnly = true;
      default =
        let
          type = if cfg.hostKeys.${me} ? mldsa44-ed25519 then "mldsa44-ed25519" else "ed25519";
        in
        (lib.findFirst (key: key.type == type) null config.services.openssh.hostKeys).path;
    };
    tcpPortsFrom = lib.mkOption {
      description = "TCP ports that this machine, which isn't the hub, serves on its mesh address to one machine alone, by that one's hostname.";
      type = lib.types.attrsOf (lib.types.listOf lib.types.port);
      default = { };
    };
    interfaces = lib.mkOption {
      description = "The interfaces that the mesh's addresses are reached by.";
      type = lib.types.listOf lib.types.str;
      default = [ ];
    };
    address = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      default = cfg.hosts.${me}.address;
    };
    statusFile = lib.mkOption {
      description = "What mesh-status prints, a peer a line: its name, and when it last shook hands or how it is reached.";
      type = lib.types.str;
      readOnly = true;
      default = "/run/mesh-status";
    };
    statusPackage = lib.mkOption {
      description = "mesh-status: one line with each peer's last WireGuard handshake, for those who can't run wg (it needs root).";
      type = lib.types.package;
      readOnly = true;
      default = meshStatus;
    };
    hubAddress = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      default = cfg.hosts.${cfg.hub}.address;
    };
  };

  config = {
    networking.wireguardMesh.interfaces = [ "wg0" ];
    networking.wireguard.interfaces.wg0 = {
      ips = [ "${cfg.address}/32" ];
      listenPort = lib.mkIf (isHub || onLAN) cfg.port;
      inherit (cfg) privateKeyFile;
      generatePrivateKeyFile = true;
      peers = lib.mapAttrsToList (
        name: host:
        {
          inherit (host) publicKey;
          presharedKeyFile = presharedKeyFile host;
          allowedIPs = [ (if name == cfg.hub then cfg.subnet else "${host.address}/32") ];
        }
        // lib.optionalAttrs (!isHub) {
          endpoint = "${if name == cfg.hub then cfg.endpoint else host.lanAddress}:${toString cfg.port}";
          persistentKeepalive = 25;
        }
      ) peers;
    };
    systemd.services.wireguard-wg0.unitConfig.RequiresMountsFor = builtins.dirOf cfg.privateKeyFile;
    # For every peer's unit. At boot the hub's name may not resolve yet, at which wg gives up. A periodic refresh would try again too, but would
    # also put the former key back while mesh-preshared-key places a new one
    systemd.units."wireguard-wg0-peer-.service" = {
      overrideStrategy = "asDropin";
      text = ''
        [Unit]
        StartLimitIntervalSec=0
        [Service]
        Restart=on-failure
        RestartSec=5
      '';
    };

    systemd.tmpfiles.rules = [
      "d ${cfg.presharedKeyDirectory} 0700 root root -"
    ]
    ++ lib.mapAttrsToList (_: host: "f ${presharedKeyFile host} 0600 root root -") peers;

    environment.systemPackages = [
      meshStatus
      placePresharedKey
    ];
    systemd.services.mesh-status = {
      after = [ "wireguard-wg0.service" ];
      path = [
        pkgs.wireguard-tools
        pkgs.gawk
      ];
      serviceConfig.Type = "oneshot";
      script = lib.mkMerge [
        ''
          handshakes=$(wg show wg0 latest-handshakes)
          {
          ${lib.concatStrings (
            lib.mapAttrsToList (name: host: ''
              echo "${name} $(awk -v key='${host.publicKey}' '$1 == key { print $2 }' <<< "$handshakes" | grep . || echo 0)"
            '') peers
            ++ lib.mapAttrsToList (name: host: ''
              echo "${name} nokey"
            '') keyless
          )}
          } > ${cfg.statusFile}.new
        ''
        (lib.mkAfter ''
          chmod 644 ${cfg.statusFile}.new
          mv ${cfg.statusFile}.new ${cfg.statusFile}
        '')
      ];
    };
    systemd.timers.mesh-status = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "10s";
        OnUnitActiveSec = "15s";
        AccuracySec = "1s";
      };
    };
    networking.networkmanager.unmanaged = [ "interface-name:wg0" ];

    networking.hosts = lib.mkMerge [
      (lib.mapAttrs' (name: host: lib.nameValuePair host.address [ name ]) (removeAttrs cfg.hosts [ me ]))
      # over the mesh, as it is to answer the mesh's machines alone
      {
        ${cfg.hosts.${cfg.hub}.address} = [
          "private.git.${cfg.endpoint}"
          "git.eridu.foo"
        ];
      }
    ];

    programs.ssh.knownHosts = lib.mapAttrs (name: publicKey: {
      extraHostNames = [ cfg.hosts.${name}.address ];
      inherit publicKey;
    }) (lib.intersectAttrs cfg.hosts cfg.hostKey);

    networking.firewall = {
      interfaces.wg0.allowedTCPPorts = [ 22 ];
      allowedUDPPorts = lib.optional (isHub || onLAN) cfg.port;
      # the hub's firewall is nftables, which takes no commands
      extraCommands = lib.mkIf (!isHub) (
        lib.concatStrings (
          lib.concatMap (
            interface:
            lib.mapAttrsToList (name: ports: ''
              iptables -A nixos-fw -i ${interface} -s ${cfg.hosts.${name}.address} -p tcp -m multiport --dports ${
                lib.concatMapStringsSep "," toString ports
              } -j nixos-fw-accept
            '') cfg.tcpPortsFrom
          ) cfg.interfaces
        )
      );
    }
    // lib.optionalAttrs isHub {
      filterForward = true;
      extraForwardRules = ''iifname "wg0" oifname "wg0" accept'';
    };
    boot.kernel.sysctl = lib.mkIf isHub { "net.ipv4.ip_forward" = 1; };
  };
}
