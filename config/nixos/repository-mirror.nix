# A mirror of eridu.git where eridu has it, whose objects the merge runner's clones borrow (merge-runner/src/MergeRunner.hs).
{ pkgs, ... }:
let
  repository = "/data/git/eridu.git";
in
{
  users.users.git-mirror = {
    isSystemUser = true;
    group = "git-mirror";
  };
  users.groups.git-mirror = { };
  systemd.tmpfiles.rules = [ "d ${dirOf repository} 0755 git-mirror git-mirror -" ];

  programs.git.enable = true;
  programs.git.config = {
    safe.directory = "${dirOf repository}/*";
    # a clone made on eridu has its origin there as a path
    url."git@eridu:/data/git/".insteadOf = "/data/git/";
  };

  systemd.services.repository-mirror = {
    path = [ pkgs.git ];
    startAt = "*:0/10";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig.RequiresMountsFor = dirOf repository;
    serviceConfig = {
      Type = "oneshot";
      User = "git-mirror";
    };
    script = ''
      [ -d ${repository} ] || git init --quiet --bare --initial-branch=main ${repository}
      git -C ${repository} fetch --quiet https://private.git.eridu.systems/eridu +refs/heads/main:refs/heads/main
    '';
  };
}
