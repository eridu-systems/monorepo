# The agents' side of the logins of logins.nix and git-ssh.nix: their ssh config, and the keys that all of them share.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  keyGroup = "mrkvh-gateway";
  keyDirectory = "/data/mrkvh-gateway";
  # ssh offers them in this order
  keyTypes = [
    "mldsa44-ed25519"
    "ed25519"
  ];
  keyOf = type: "${keyDirectory}/id_${lib.replaceStrings [ "-" ] [ "_" ] type}";
in
{
  users.groups.${keyGroup} = { };

  systemd.tmpfiles.rules = [ "d ${keyDirectory} 0755 root root -" ];

  # Made once, and kept on /data. The public halves are the lines of keys/agent.pub in the repository private.
  systemd.services.mrkvh-gateway-key = {
    description = "make the agents' ssh keys to the other machines, once";
    wantedBy = [ "multi-user.target" ];
    unitConfig.RequiresMountsFor = keyDirectory;
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    path = [
      pkgs.coreutils
      pkgs.openssh
    ];
    script = lib.concatMapStrings (
      type:
      let
        key = keyOf type;
      in
      ''
        if [ ! -e ${key} ]; then
          rm -f ${key}.new ${key}.new.pub
          ssh-keygen -q -t ${type} -N "" -C mrkvh-gateway@eridu -f ${key}.new
          chgrp ${keyGroup} ${key}.new
          chmod 0640 ${key}.new
          mv ${key}.new.pub ${key}.pub
          mv ${key}.new ${key}
        fi
      ''
    ) keyTypes;
  };
  # ssh refuses an included file it doesn't own, and the agents' sandboxes see
  # the store as nobody's, so the Include of systemd's proxy, which nothing
  # here uses, would stop every agent's ssh.
  programs.ssh.systemd-ssh-proxy.enable = false;
  # `ssh HOST` logs in as agent, and `ssh sudoer@HOST` as sudoer, for the agents whose home has a key for it.
  # A dead machine is an error within seconds: ssh gives up connecting after ten, and a session that gets no
  # answer after forty-five. ssh's ~ is the passwd home, which is / for a DynamicUser, so sudoer's key is found by $HOME.
  # The last Match leaves out the users that other programs name (nix's builds log in as nixbuild,
  # CI as ci, eridu-deploy as deploy).
  programs.ssh.extraConfig =
    let
      mesh = config.networking.wireguardMesh;
      identityFiles = lib.concatMapStringsSep "\n  " (type: "IdentityFile ${keyOf type}") keyTypes;
      names = hosts: lib.concatStringsSep "," (lib.attrNames hosts);
      # a machine's own name is on its loopback, which the agents' units deny
      addresses = lib.concatStrings (
        lib.mapAttrsToList (name: host: ''
          Match originalhost ${name}
            HostName ${host.address}
        '') mesh.hosts
      );
    in
    addresses
    + ''
      Match originalhost ${names mesh.hosts}
        ConnectTimeout 10
        ServerAliveInterval 15
        ServerAliveCountMax 3

      Match originalhost ${names mesh.hosts} user sudoer
        IdentityFile ''${HOME}/.ssh/sudoer
        IdentitiesOnly yes

      Match originalhost ${mesh.hub} user git
        ${identityFiles}
        IdentitiesOnly yes

      Match originalhost ${
        names (removeAttrs mesh.hosts [ mesh.hub ])
      } user *,!sudoer,!ci,!deploy,!nixbuild
        User agent
        ${identityFiles}
        IdentitiesOnly yes
    '';
}
