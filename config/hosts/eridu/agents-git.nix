# The agents' public repositories, which their machine sends here (nixos/published-git.nix) as `NAME/git/…`, linked among the operator's as /data/git/NAME.
{
  config,
  lib,
  pkgs,
  agentsHost,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  directory = "/data/agents-git";
in
{
  users.users.agents-git = {
    isSystemUser = true;
    group = "agents-git";
    useDefaultShell = true;
    openssh.authorizedKeys.keys = map (
      key:
      ''restrict,from="${
        mesh.hosts.${agentsHost}.address
      }",command="${lib.getExe pkgs.rrsync} -wo ${directory}" ${key}''
    ) (lib.attrValues mesh.hostKeys.${agentsHost});
  };
  users.groups.agents-git = { };
  # git compares the path that the link leads to; a list, as only that adds to another module's safe.directory
  programs.git.config = [ { safe.directory = "${directory}/*"; } ];
  systemd.tmpfiles.rules = [ "d ${directory} 0755 agents-git agents-git -" ];

  systemd.paths.link-agents-git = {
    wantedBy = [ "multi-user.target" ];
    pathConfig.PathChanged = directory;
  };
  systemd.services.link-agents-git = {
    wantedBy = [ "multi-user.target" ];
    unitConfig.RequiresMountsFor = directory;
    serviceConfig.Type = "oneshot";
    script = ''
      for sent in ${directory}/*; do
        link=/data/git/''${sent##*/}
        [ ! -d "$sent" ] || { [ -e "$link" ] && [ ! -L "$link" ]; } || ln -sfn "$sent/git" "$link"
      done
    '';
  };
}
