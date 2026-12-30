# The agents' way to the operator's repositories from another machine: the user `git`. It logs in with the agents'
# key, from the mesh alone, and can run only what `git-ssh-shell` allows, on repositories under `root`.
{
  config,
  lib,
  pkgs,
  loginKeys,
  ...
}:
let
  cfg = config.services.gitSSH;

  # SSH_ORIGINAL_COMMAND is what git clients send (`git-upload-pack 'PATH'`, `git-receive-pack 'PATH'`) or what the merge
  # runner sends (`git -C PATH …`). PATH must lie under the root, and never in passwords.git.
  gitSSHShell = pkgs.writers.writePython3Bin "git-ssh-shell" { flakeIgnore = [ "E501" ]; } (
    builtins.readFile ./git-ssh-shell.py
  );
in
{
  options.services.gitSSH = {
    enable = lib.mkEnableOption "the user `git`, whom the agents' key logs in to run git on the repositories under `root`";
    root = lib.mkOption {
      type = lib.types.str;
      default = "/data/git";
    };
    from = lib.mkOption {
      description = "The networks that `git` may log in from.";
      type = lib.types.listOf lib.types.str;
      default = [ config.networking.wireguardMesh.subnet ];
    };
  };

  config = lib.mkIf cfg.enable {
    users.groups.git = { };
    users.groups.git-writers = { };
    users.users.git = {
      isSystemUser = true;
      group = "git";
      extraGroups = [ "git-writers" ];
      home = "/var/empty";
      useDefaultShell = true;
      openssh.authorizedKeys.keyFiles = [
        loginKeys.agent
        loginKeys.subagents
      ];
    };

    # sshd takes the first value of a keyword, so the block that refuses other networks comes first
    services.openssh.extraConfig = ''
      Match User git Address *,!${lib.concatStringsSep ",!" cfg.from}
        DenyUsers git

      Match User git
        ForceCommand ${lib.getExe gitSSHShell} ${cfg.root}
        PermitTTY no
        AllowTcpForwarding no
        AllowAgentForwarding no
        X11Forwarding no
        PermitTunnel no
        PermitUserRC no
    '';

    # No logind session for `git`: its user manager would start and stop with each connection, and a switch that finds it
    # stopping fails. The class background-light still makes /run/user/UID, by which the switch looks for a manager.
    security.pam.services.sshd.rules.session.git-without-systemd = {
      order = config.security.pam.services.sshd.rules.session.systemd.order - 1;
      control = "[success=1 default=ignore]";
      modulePath = "${config.security.pam.package}/lib/security/pam_succeed_if.so";
      args = [
        "quiet"
        "user"
        "="
        "git"
      ];
    };
  };
}
