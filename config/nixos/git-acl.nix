# Who writes the operator's repositories besides them: the group git-writers, which the users `git` (git-ssh.nix) and `ci` are in.
{
  lib,
  pkgs,
  username,
  ...
}:
let
  # the second holds those in the operator's home, which the first links to (hosts/eridu/operator-git.nix)
  gitRoots = [
    "/data/git"
    "/data/${username}-git"
  ];
  # the operator's repos in gitRoots that no one else can touch
  privateRepos = [ "passwords.git" ];
  gitWriters = "git-writers";
in
{
  users.groups.${gitWriters} = { };

  # the operator's repos, but for the private ones, are the writers' too, through ACLs that new files inherit, and
  # that override the writers' umask. Content git-annex froze stays read-only, as its owner made it.
  # Run again (`systemctl restart ${username}-git-acl`) for a repo made since boot.
  systemd.services."${username}-git-acl" = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.RequiresMountsFor = gitRoots;
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    path = [
      pkgs.acl
      pkgs.findutils
    ];
    script = ''
      shopt -s nullglob
      for repo in ${lib.concatMapStringsSep " " (root: "${root}/*.git") gitRoots}; do
        case "''${repo##*/}" in
          ${lib.concatStringsSep "|" privateRepos}) continue ;;
        esac
        find "$repo" ! -type l \( \
          -perm -u=w -exec setfacl -m g:${gitWriters}:rwX,u:${username}:rwX {} + -o \
          -exec setfacl -m g:${gitWriters}:rX,u:${username}:rX {} + \)
        find "$repo" -type d -perm -u=w -exec setfacl -m d:g:${gitWriters}:rwX,d:u:${username}:rwX {} +
      done
    '';
  };
}
