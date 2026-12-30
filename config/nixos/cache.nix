# Every machine signs the paths in its store with a key of its own, and some serve theirs on the mesh with harmonia, which
# the others substitute from (CACHE.md)
{
  config,
  lib,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  port = 5000;
  inherit (mesh) signingKeys caches;
  directory = if me == mesh.hub then "/data/nix-serve" else "/persist/nix-signing";
  secretKey = "${directory}/secret-key";
  keyName =
    if signingKeys ? ${me} then
      lib.head (lib.splitString ":" (lib.last signingKeys.${me}))
    else
      "${me}.eridu.foo-1";
  signed = "${directory}/signed-with-${keyName}";
in
{
  options.networking.wireguardMesh = {
    signingKeys = lib.mkOption {
      description = "The public halves of the keys each machine has signed with, the current one last.";
      type = lib.types.attrsOf (lib.types.listOf lib.types.str);
      default = { };
    };
    caches = lib.mkOption {
      description = "The machines that serve their store. One that is off costs each nix command of the others 11 s, so adze isn't one.";
      type = lib.types.listOf lib.types.str;
      default = [
        "eridu"
        "mattock"
        "ur"
      ];
    };
  };

  config = lib.mkMerge [
    {
      nix.settings = {
        extra-substituters = map (host: "http://${mesh.hosts.${host}.address}:${toString port}") (
          lib.remove me caches
        );
        extra-trusted-public-keys = lib.concatLists (lib.attrValues signingKeys);
        connect-timeout = 2;
        # without it, a cache that answered this week and is off now fails every build
        fallback = true;
        secret-key-files = [ secretKey ];
      };

      # the daemon fails every build while the secret is missing
      systemd.services.nix-signing-key = {
        wantedBy = [ "multi-user.target" ];
        before = [ "nix-daemon.service" ];
        unitConfig.RequiresMountsFor = directory;
        serviceConfig.Type = "oneshot";
        serviceConfig.RemainAfterExit = true;
        path = [ config.nix.package ];
        script = ''
          mkdir -p ${directory}
          if [ ! -e ${secretKey} ]; then
            (umask 077; nix-store --generate-binary-cache-key ${keyName} ${secretKey} ${directory}/public-key)
            echo "The line for signing-keys.nix in the repository private: ${me} = [ \"$(cat ${directory}/public-key)\" ];"
          fi
        '';
      };

      # what was built before there was a key: other machines take only signed inputs for a build
      systemd.services.nix-sign-store = {
        wantedBy = [ "multi-user.target" ];
        requires = [ "nix-signing-key.service" ];
        after = [ "nix-signing-key.service" ];
        unitConfig.ConditionPathExists = "!${signed}";
        serviceConfig.Nice = 19;
        serviceConfig.IOSchedulingClass = "idle";
        path = [ config.nix.package ];
        script = ''
          nix --extra-experimental-features nix-command store sign --all --key-file ${secretKey}
          touch ${signed}
        '';
      };
    }
    (lib.mkIf (lib.elem me caches) {
      services.harmonia.cache = {
        enable = true;
        signKeyPaths = [ secretKey ];
        settings.bind = "${mesh.address}:${toString port}";
      };
      # wg0 may come up after the socket
      systemd.sockets.harmonia.socketConfig.FreeBind = true;
      systemd.services.harmonia.requires = [ "nix-signing-key.service" ];
      systemd.services.harmonia.after = [ "nix-signing-key.service" ];
      networking.firewall.interfaces.wg0.allowedTCPPorts = [ port ];
    })
  ];
}
