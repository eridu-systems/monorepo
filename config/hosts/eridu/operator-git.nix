# The operator's own repositories, which live in their owner's home, linked among the others as /data/git/NAME.git.
{ config, username, ... }:
let
  home = "${config.users.users.${username}.home}/git";
  # the servers' way there, as that home is closed to them
  directory = "/data/${username}-git";
in
{
  systemd.mounts = [
    {
      wantedBy = [ "multi-user.target" ];
      what = home;
      where = directory;
      type = "none";
      options = "bind";
    }
  ];
  systemd.tmpfiles.rules = [ "d ${home} 0755 ${username} users -" ];
  # git compares the path that the link leads to; a list, as only that adds to another module's safe.directory
  programs.git.config = [ { safe.directory = "${directory}/*"; } ];

  systemd.paths."link-${username}-git" = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.RequiresMountsFor = directory;
    pathConfig.PathChanged = directory;
  };
  systemd.services."link-${username}-git" = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.RequiresMountsFor = directory;
    serviceConfig.Type = "oneshot";
    script = ''
      shopt -s nullglob
      for repository in ${directory}/*.git; do
        link=/data/git/''${repository##*/}
        [ -e "$link" ] || ln -sfn "$repository" "$link"
      done
    '';
  };
}
