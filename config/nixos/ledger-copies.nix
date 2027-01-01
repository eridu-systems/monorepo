# A machine's ledgers are copied to another machine as they grow, some ten seconds behind (Litestream, over ssh, compressed), so that no one disk has the only one.
# A service whose ledger is gone starts with the copy: were it to begin a new one, that would take the copy's place.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  # Its copies are right after a power cut too: before 0.5.21 it could go on from writes that the cut had undone, and what it restored then was corrupt (its issue 1546). nixpkgs has 0.5.19.
  # It asks the server for the host key that it was given, as Go's ssh otherwise takes the Ed25519 one of a server that has an ML-DSA one too.
  # What it sends over sftp is compressed as one stream, which `unzstd` turns into sftp again on the server. LITESTREAM_SFTP_UPLOAD_LIMIT is how many bytes a second it may send, for all databases together.
  litestream = pkgs.litestream.overrideAttrs (
    final: previous: {
      version = "0.5.21";
      src = pkgs.fetchFromGitHub {
        owner = "benbjohnson";
        repo = "litestream";
        tag = "v${final.version}";
        hash = "sha256-zOTgqUa1+2SG2IlkPe/ujx3RZxfZ/LTqSyWT6pAci5U=";
      };
      patches = (previous.patches or [ ]) ++ [
        ./litestream-host-key.patch
        ./litestream-upload.patch
      ];
      # they race the clock, and fail on a busy builder
      doCheck = false;
      vendorHash = "sha256-pGzqIqNgjl35qVh9yGpH+vH4ukqpnPr1NtNdsnL/mmo=";
    }
  );
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  # who has the copies of whose ledgers
  keepers = {
    ur = "eridu";
    eridu = "ur";
  };
  keptHere = lib.filter (host: keepers.${host} == me) (lib.attrNames keepers);
  ledgers = config.services.ledgerCopies;
  user = host: "ledgers-of-${host}";
  directory = "/data/ledger-copies";
  settings = (pkgs.formats.yaml { }).generate "litestream.yml" {
    logging.level = "warn";
    # each level, and each snapshot, sends again what was sent before
    levels = [ { interval = "1h"; } ];
    snapshot.interval = "168h";
    dbs = lib.mapAttrsToList (service: file: {
      path = file;
      # the changes of this long are one file
      monitor-interval = "10s";
      replica = {
        type = "sftp";
        host = "${mesh.hosts.${keepers.${me}}.address}:22";
        host-key = mesh.hostKey.${keepers.${me}};
        user = user me;
        key-path = mesh.loginKeyFile;
        path = "/copies/${service}";
        auto-recover = true;
      };
    }) ledgers;
  };
  bringBack = pkgs.writeShellApplication {
    name = "bring-back-ledger";
    runtimeInputs = [ litestream ];
    text = ''
      [ ! -e "$1" ] || exit 0
      litestream restore -config ${settings} -if-replica-exists "$1"
      [ ! -e "$1" ] || chown --reference="$(dirname "$1")" "$1"
    '';
  };
  # what a login of `ledgers-of-*` runs, which has nothing but the copies
  serve =
    host:
    pkgs.writeShellApplication {
      name = "serve-ledger-copies";
      runtimeInputs = [
        litestream
        pkgs.bubblewrap
      ];
      text = ''
        server="${pkgs.openssh}/libexec/sftp-server -d /"
        [ "''${SSH_ORIGINAL_COMMAND-}" != sftp-zstd ] || server="unzstd | $server"
        exec bwrap --unshare-all --die-with-parent --new-session --ro-bind /nix/store /nix/store --ro-bind /etc/passwd /etc/passwd --dev /dev --bind ${directory}/${host}/copies /copies ${pkgs.runtimeShell} -c "$server"
      '';
    };
  check = pkgs.writeShellApplication {
    name = "check-ledger-copies";
    runtimeInputs = [
      litestream
      pkgs.sqlite
    ];
    text = ''
      failed=0
      trap 'rm -f "$CACHE_DIRECTORY"/copy.db*' EXIT
      ledgers=(${lib.escapeShellArgs (lib.attrValues ledgers)})
      for ledger in "''${ledgers[@]}"; do
        copy=$CACHE_DIRECTORY/copy.db
        rm -f "$copy"*
        if [ ! -e "$ledger" ]; then
          litestream restore -config ${settings} -if-replica-exists -o "$copy" "$ledger" || failed=1
          # without a copy either, its service hasn't begun one
          [ ! -e "$copy" ] || { echo "$ledger: is gone, and has a copy"; failed=1; }
          continue
        fi
        before=$(sqlite3 -readonly "$ledger" "select count(*) from kushim_events")
        litestream restore -config ${settings} -o "$copy" "$ledger" || { echo "$ledger: its copy can't be brought back"; failed=1; continue; }
        state=$(sqlite3 "$copy" "pragma quick_check(1)" 2>&1) || true
        copied=$(sqlite3 "$copy" "select count(*) from kushim_events" 2>/dev/null) || copied=0
        echo "$ledger: $before events, $copied in the copy, which is $state"
        # what came in the last seconds may be missing
        [ "$state" = ok ] && [ "$((copied + 100))" -ge "$before" ] || failed=1
      done
      exit "$failed"
    '';
  };
in
{
  options.services.ledgerCopies = lib.mkOption {
    description = "The files of this machine's ledgers, by the systemd service that each is of.";
    type = lib.types.attrsOf lib.types.str;
    default = { };
  };

  config = lib.mkMerge [
    (lib.mkIf (ledgers != { }) {
      systemd.services =
        lib.mapAttrs (_: file: {
          after = [ "network-online.target" ];
          wants = [ "network-online.target" ];
          serviceConfig = {
            ExecStartPre = lib.mkBefore [ "+${lib.getExe bringBack} ${file}" ];
            # the copy of a large ledger takes minutes
            TimeoutStartSec = "infinity";
          };
        }) ledgers
        // {
          ledger-copies = {
            description = "copies this machine's ledgers to ${keepers.${me}}";
            wantedBy = [ "multi-user.target" ];
            after = [ "network-online.target" ] ++ map (service: "${service}.service") (lib.attrNames ledgers);
            wants = [ "network-online.target" ];
            # 1 Mbit/s, with what ssh and WireGuard add
            environment.LITESTREAM_SFTP_UPLOAD_LIMIT = "110000";
            serviceConfig = {
              ExecStart = "${lib.getExe litestream} replicate -config ${settings}";
              Restart = "always";
              RestartSec = 5;
              NoNewPrivileges = true;
              PrivateTmp = true;
              PrivateDevices = true;
              ProtectSystem = "strict";
              ProtectHome = true;
              ReadWritePaths = map dirOf (lib.attrValues ledgers);
            };
          };
          ledger-copies-check = {
            description = "brings the copies of this machine's ledgers back beside them, and fails if one is broken or behind";
            startAt = "09:30";
            serviceConfig = {
              Type = "oneshot";
              ExecStart = lib.getExe check;
              Nice = 10;
              CacheDirectory = "ledger-copies-check";
              CacheDirectoryMode = "0700";
            };
          };
        };
    })
    {
      users.users = lib.listToAttrs (
        map (host: {
          name = user host;
          value = {
            isSystemUser = true;
            group = user host;
            # sshd runs the ForceCommand with it
            useDefaultShell = true;
            openssh.authorizedKeys.keys = [
              ''restrict,from="${mesh.hosts.${host}.address}" ${mesh.hostKey.${host}}''
            ];
          };
        }) keptHere
      );
      users.groups = lib.genAttrs (map user keptHere) (_: { });
      systemd.tmpfiles.rules = lib.concatMap (host: [
        "d ${directory} 0755 root root -"
        "d ${directory}/${host} 0755 root root -"
        "d ${directory}/${host}/copies 0700 ${user host} ${user host} -"
      ]) keptHere;
      services.openssh.extraConfig = lib.concatMapStrings (host: ''
        Match User ${user host}
          ForceCommand ${lib.getExe (serve host)}
      '') keptHere;
    }
    # the hub's sshd has no AllowUsers: one name in it would shut everyone else out
    (lib.mkIf (keptHere != [ ] && me != mesh.hub) {
      services.openssh.settings.AllowUsers = map user keptHere;
    })
  ];
}
