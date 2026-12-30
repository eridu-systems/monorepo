# The agents' public repositories, those in the `git/` of each home that have a git-daemon-export-ok, sent to eridu, which serves them (hosts/eridu/agents-git.nix).
{
  config,
  lib,
  pkgs,
  ...
}:
let
  # NAME/git of each agent, to which its home, which is closed, has a link
  published = "/data/published-git";
  agents = lib.attrNames config.eridu.agentPrograms;
in
{
  systemd.tmpfiles.rules = [
    "d ${published} 0755 root root -"
  ]
  ++ lib.concatMap (name: [
    "d ${published}/${name} 0755 root root -"
    "d ${published}/${name}/git 0755 ${name} ${name} -"
    # the agents' umask is 0027, which a default ACL overrides
    "a ${published}/${name}/git - - - - d:u::rwx,d:g::r-x,d:o::r-x"
  ]) agents;

  # As a user that reads only what everyone can, as what it reads is published
  systemd.services =
    lib.genAttrs' agents (
      name:
      lib.nameValuePair "merkavah-v3-${name}" {
        preStart = "[ -e git ] || ln -s ${published}/${name}/git git";
        serviceConfig.ReadWritePaths = [ "${published}/${name}/git" ];
      }
    )
    // {
      publish-git = {
        path = [
          pkgs.openssh
          pkgs.rsync
        ];
        startAt = "*:0/5";
        unitConfig.RequiresMountsFor = published;
        serviceConfig = {
          Type = "oneshot";
          DynamicUser = true;
          LoadCredential = "key:/etc/ssh/ssh_host_mldsa44_ed25519_key";
          # a repository that changes meanwhile
          SuccessExitStatus = 24;
        };
        script = ''
          shopt -s nullglob
          directories=() public=()
          for directory in ${published}/*/git; do
            # what follows the dot is the path on eridu, NAME/git
            directories+=("${published}/.''${directory#${published}}/")
            for mark in "$directory"/*/git-daemon-export-ok; do
              repository=''${mark%/*}
              repository=''${repository#${published}}
              # its name is no pattern
              public+=("--include=''${repository//[\\*?[]/\\&}/***")
            done
          done
          [ ''${#directories[@]} -gt 0 ] || exit 0
          # a directory that can't be read doesn't keep what was deleted elsewhere
          rsync --recursive --links --safe-links --perms --chmod=Du=rwx,Dgo=rx,Fu=rwX,Fgo=rX --times --relative --no-implied-dirs --delete-excluded --ignore-errors \
            "''${public[@]}" --exclude='/*/git/*' \
            --rsh="ssh -i $CREDENTIALS_DIRECTORY/key -o IdentitiesOnly=yes -o BatchMode=yes -o ConnectTimeout=20" \
            "''${directories[@]}" agents-git@eridu:/
        '';
      };
    };
}
