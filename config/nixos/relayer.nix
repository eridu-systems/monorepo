# relayer (../../relayer), as a service that the agents' requests go to.
{
  config,
  lib,
  pkgs,
  relayer,
  ...
}:
let
  cfg = config.services.relayer;
  system = pkgs.stdenv.hostPlatform.system;
  keyGroup = "relayer-key";
  directory = "/data/relayer";

  configurationFile = (pkgs.formats.json { }).generate "relayer.json" {
    host = "127.0.0.1";
    inherit (cfg) port keyFile accounts;
    stateDirectory = "/var/lib/relayer";
    claude = lib.getExe cfg.claude;
    agy = lib.getExe cfg.agy;
    idleGrace = 60;
    cacheLifetime = 3600;
    # Merkavah keeps its agents' caches warm itself (Merkavah.KeepWarm).
    refreshes = 0;
    toolTimeout = 3600;
  };

  # The keep-warm check runs on the first of these; `sudo relayer-smoke --oauth-token-file FILE keep-warm` checks another.
  tokenFiles = lib.catAttrs "oauthTokenFile" cfg.accounts;

  # relayer replaces a ChatGPT login's file at each refresh, so each has a directory that relayer writes.
  loginDirectories = map dirOf (lib.catAttrs "loginFile" cfg.accounts);

  # What the operator runs after a deploy (`sudo relayer-smoke`): the live checks of relayer's scripts/smoke
  # against the service, and its keep-warm check against a relayer of its own, started from the same token.
  # Never from CI: it spends the subscription.
  smoke = pkgs.writeShellScriptBin "relayer-smoke" ''
    exec ${relayer.packages.${system}.smoke}/bin/relayer-smoke \
      --url http://127.0.0.1:${toString cfg.port} --key-file ${cfg.keyFile} \
      ${lib.optionalString (tokenFiles != [ ]) "--oauth-token-file ${lib.head tokenFiles}"} \
      --relayer ${cfg.package}/bin/relayer --claude ${lib.getExe cfg.claude} "$@"
  '';
in
{
  options.services.relayer = {
    enable = lib.mkEnableOption "relayer, which serves Anthropic's and OpenAI's APIs from a pool of AI accounts";

    package = lib.mkOption {
      type = lib.types.package;
      default = relayer.packages.${system}.default;
    };

    claude = lib.mkOption {
      type = lib.types.package;
      default = relayer.packages.${system}.claude-code;
      description = "The Claude Code CLI that relayer runs: the pinned copy, patched so that it adds no text to what the model is sent (`relayer/nix/claude-code-patch.hs` says what).";
    };

    agy = lib.mkOption {
      type = lib.types.package;
      default = relayer.packages.${system}.agy;
      description = "The Antigravity CLI that relayer runs for the Gemini models: the pinned, patched copy of `relayer/nix/agy.nix`, the version whose conversations relayer writes. Its login is the one in `/var/lib/relayer/agy` (the CLI's HOME), made as the service user.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 8200;
      description = "Where relayer listens, on 127.0.0.1 alone.";
    };

    keyFile = lib.mkOption {
      type = lib.types.path;
      default = "${directory}/api-key";
      description = "The key that clients send as `x-api-key` or as a bearer token. `relayer-key.service` makes it once and keeps it. Whoever reads it can spend the subscription.";
    };

    keyReaders = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "The users that read the key (they join the group `${keyGroup}`), so those that may call relayer.";
    };

    accounts = lib.mkOption {
      type = lib.types.listOf (pkgs.formats.json { }).type;
      example = [
        {
          name = "barley";
          kind = "claude-code";
          modelPrefix = "claude-";
          oauthTokenFile = "${directory}/oauth-token-barley";
        }
      ];
      description = ''
        The accounts that relayer pools, as its configuration file has them: `name`, `kind` (`claude-code`, `agy`, `chatgpt`, `openai`, `chat-completions` or `api-key`) and `modelPrefix` or `models`. A command-line agent's account may have a `stateDirectory` (`/var/lib/relayer/accounts/NAME` by default), and one of Claude Code has its login in `oauthTokenFile`.

        That file holds the token that `claude setup-token` prints, on a machine logged in to the subscription. Place it once with
        `sudo install -m 0640 -g relayer /dev/stdin ${directory}/oauth-token-barley`: paste the token, press Enter and then Ctrl-D. relayer reads the file at each request, so a new token needs no restart; until it exists the account is passed over, and a request that no other account serves fails with 502.

        A `chatgpt` account has the login that Codex makes, in `loginFile`: the `auth.json` of a directory of its own outside `/var/lib`. Make it once, with `sudo -u relayer CODEX_HOME=DIRECTORY codex login --device-auth`. relayer renews it from then on, so no Codex may use that directory.

        The others are APIs at a `baseUrl`, with a key in `keyFile` and its credit in `creditUsd`. `openai` speaks both of OpenAI's APIs (its `baseUrl` is OpenAI's by default), `chat-completions` its Chat Completions API alone (a llama.cpp, which needs no key), and `api-key` Anthropic's. The first two need no `modelPrefix` or `models`: they serve what their API lists. In `models`, `slug` is the account's own name for a model, so that accounts with different names for one share it.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    users.users = {
      relayer = {
        isSystemUser = true;
        group = "relayer";
        extraGroups = [ keyGroup ];
        home = "/var/lib/relayer";
      };
    }
    // lib.genAttrs cfg.keyReaders (_: {
      extraGroups = [ keyGroup ];
    });
    users.groups.relayer = { };
    users.groups.${keyGroup} = { };

    systemd.tmpfiles.rules = [
      "d ${directory} 0755 root root -"
    ]
    ++ map (login: "d ${login} 0700 relayer relayer -") loginDirectories;

    # Made once, and kept on /data.
    systemd.services.relayer-key = {
      description = "make relayer's API key, once";
      wantedBy = [ "multi-user.target" ];
      unitConfig.RequiresMountsFor = directory;
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      path = [ pkgs.coreutils ];
      script = ''
        if [ ! -e ${cfg.keyFile} ]; then
          umask 077
          od -An -N32 -tx1 /dev/urandom | tr -d ' \n' > ${cfg.keyFile}.new
          chgrp ${keyGroup} ${cfg.keyFile}.new
          chmod 0640 ${cfg.keyFile}.new
          mv ${cfg.keyFile}.new ${cfg.keyFile}
        fi
      '';
    };

    # /var/lib/relayer is wiped at boot like the rest of /, but /var/lib/relayer/agy (the Gemini login) is persisted by agents-host.nix: the sessions' transcripts are made again, and Claude Code's logins are the token files
    systemd.services.relayer = {
      description = "relayer, Claude Code behind the Messages API";
      wantedBy = [ "multi-user.target" ];
      requires = [ "relayer-key.service" ];
      after = [
        "relayer-key.service"
        "network-online.target"
      ];
      wants = [ "network-online.target" ];
      path = [
        pkgs.bash
        pkgs.coreutils
      ];
      serviceConfig = {
        ExecStart = "${cfg.package}/bin/relayer serve ${configurationFile}";
        User = "relayer";
        Group = "relayer";
        StateDirectory = "relayer";
        StateDirectoryMode = "0700";
        Restart = "on-failure";
        UMask = "0077";
        NoNewPrivileges = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectSystem = "strict";
        ReadWritePaths = loginDirectories;
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
        ];
      };
    };

    environment.systemPackages = [
      smoke
      cfg.package
    ];
  };
}
