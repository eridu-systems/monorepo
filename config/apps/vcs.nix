# git and ssh with the operator's keys, unlocking them, and the password store.
{
  pkgs,
  private,
  wrappers,
  apps,
  username,
  userKeyPath,
  ...
}:
let
  # any of the operator's machines' keys may have signed a commit
  allowedSigners = pkgs.writeText "git-allowed-signers" (
    pkgs.lib.concatMapStrings (key: "${username}@eridu.foo,${username}@eridu.systems ${key}\n") (
      pkgs.lib.attrValues private.userKeys.machines
    )
  );
in
{
  # ssh to eridu is tunnelled through TLS. s_client prints "Connecting to
  # <address>" whatever -quiet says, so that line is dropped here, while
  # -verify_quiet still lets verification failures through
  tls-proxy = pkgs.writeShellApplication {
    name = "tls-proxy";
    runtimeInputs = [
      pkgs.openssl
      pkgs.gnused
    ];
    text = ''
      host=$1
      port=$2
      {
        openssl s_client -quiet -verify_quiet -verify_return_error \
          -servername "$host" -verify_hostname "$host" -connect "$host:$port" \
          2>&1 >&3 3>&- |
          sed '/^Connecting to /d' >&2 3>&-
      } 3>&1
    '';
  };

  inherit (pkgs) age;
  inherit (pkgs) minisign;
  inherit (pkgs) git-annex;

  passm = pkgs.writeShellApplication {
    name = "passm";
    runtimeInputs = [
      pkgs.age
      pkgs.jq
      pkgs.wl-clipboard
    ];
    text = builtins.readFile ./assets/passm.sh;
  };

  # scripts rather than shell functions, so every shell shares them
  gs = pkgs.writeShellScriptBin "gs" ''
    exec ${apps.git}/bin/git status --short "$@"
  '';
  glog = pkgs.writeShellScriptBin "glog" ''
    exec ${apps.git}/bin/git log --oneline --graph --exclude='*git-annex' --exclude='*synced/*' --all "$@"
  '';

  git = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.git;
    # signing shells out to ssh-keygen and pushing shells out to ssh,
    # so both have to be on git's PATH even when the caller's is bare
    runtimeInputs = [ apps.openssh ];
    flags = {
      "-c" = [
        "user.email=${username}@eridu.systems"
        "user.name=${username}"
        "pull.rebase=true"
        "gpg.format=ssh"
        "annex.autocommit=false"
        "annex.synconlyannex=true"
        "gpg.ssh.allowedSignersFile=${allowedSigners}"
        # the *public* half: ssh-keygen then signs through ssh-agent
        # rather than reading (and asking to decrypt) the private key
        "user.signingkey=${userKeyPath}.pub"
        "commit.gpgsign=true"
        "tag.gpgsign=true"
      ];
    };
  };

  openssh = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.openssh;
    flags = {
      "-F" = "${pkgs.writeTextFile {
        name = "ssh_config";
        text = ''
          Host eridu.foo eridu.systems
            ProxyCommand ${pkgs.lib.getExe apps.tls-proxy} %h 1025
            IdentityFile ${userKeyPath}

          # some networks pass no WireGuard, but do pass eridu's stunnel
          Match originalhost mattock,ur !exec "${pkgs.lib.getExe pkgs.netcat} -z -w 2 %h 22 2>/dev/null"
            ProxyJump eridu.systems

          Host *
            # a passphrase typed for one connection unlocks the key for an
            # hour, instead of once per command; unlock-keys' keys don't expire
            AddKeysToAgent 1h
        '';
      }}";
    };
  };

  # unlocking is deliberately a foreground, terminal-only step: no
  # askpass window ever opens, and once the keys are in the agent,
  # non-interactive callers (scripts, agents) can sign and push too
  unlock-keys = pkgs.writeShellApplication {
    name = "unlock-keys";
    runtimeInputs = [
      pkgs.openssh
      pkgs.coreutils
    ];
    text = ''
      # ask on this terminal; never hand off to a popup
      export SSH_ASKPASS_REQUIRE=never

      keys=("$@")
      if [ ''${#keys[@]} -eq 0 ]; then
        keys=(${userKeyPath})
      fi

      # exit 1 just means an empty agent, anything above it means no agent
      set +e
      loaded=$(ssh-add -l 2>/dev/null)
      code=$?
      set -e
      if [ "$code" -gt 1 ]; then
        echo "unlock-keys: no agent at ''${SSH_AUTH_SOCK:-<unset>}" >&2
        exit 1
      fi

      for path in "''${keys[@]}"; do
        if [ ! -r "$path" ]; then
          echo "unlock-keys: no such key: $path" >&2
          exit 1
        fi
        fingerprint=$(ssh-keygen -lf "$path.pub" | cut -d " " -f 2)
        case "$loaded" in
          *"$fingerprint"*) continue ;;
        esac
        ssh-add "$path"
      done
    '';
  };
}
