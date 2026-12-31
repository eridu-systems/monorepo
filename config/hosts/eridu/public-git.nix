# The public repository, which cgit shows at git.eridu.systems. Only the publisher (nixos/publish) writes it: its key lets it run git on this repository and nothing else.
{
  config,
  lib,
  pkgs,
  agentsHost,
  ...
}:
let
  cfg = config.services.publicGit;
  mesh = config.networking.wireguardMesh;
  shell = pkgs.writeShellScript "public-git-shell" ''
    case $SSH_ORIGINAL_COMMAND in
      "git-receive-pack '${cfg.repository}'" | "git-upload-pack '${cfg.repository}'") exec ${pkgs.git}/bin/git-shell -c "$SSH_ORIGINAL_COMMAND" ;;
      *) echo "This key is for ${cfg.repository} alone." >&2; exit 1 ;;
    esac
  '';
in
{
  options.services.publicGit = {
    repository = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      default = "/data/public-git/monorepo.git";
    };
    key = lib.mkOption {
      description = "The publisher's key, by which it also pushes to GitHub.";
      type = lib.types.str;
      default = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBesme0DcvOUonwEyIvL8eCgLq2I8DvM/fQdAKzKCcob";
    };
  };
  config = {
    users.users.public-git = {
      isSystemUser = true;
      group = "public-git";
      useDefaultShell = true;
      openssh.authorizedKeys.keys =
        map (key: ''restrict,from="${mesh.hosts.${agentsHost}.address}",command="${shell}" ${key}'')
          [
            cfg.key
            mesh.hostKeys.${agentsHost}.mldsa44-ed25519
          ];
    };
    users.groups.public-git = { };
    programs.git.config = [ { safe.directory = cfg.repository; } ];
    systemd.tmpfiles.rules = [ "d ${dirOf cfg.repository} 0755 public-git public-git -" ];
    systemd.services.public-git = {
      wantedBy = [ "multi-user.target" ];
      unitConfig = {
        RequiresMountsFor = dirOf cfg.repository;
        ConditionPathExists = "!${cfg.repository}";
      };
      serviceConfig = {
        Type = "oneshot";
        User = "public-git";
      };
      script = "${lib.getExe pkgs.git} init --quiet --bare --initial-branch=main ${cfg.repository}";
    };
  };
}
