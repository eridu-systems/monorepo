# What eridu keeps across boots: `/` is wiped at each, so a new stateful service lists its directories here.
{
  config,
  pkgs,
  utils,
  ...
}:
let
  rootDevice = config.fileSystems."/".device;
in
{
  imports = [ ../../nixos/persist-contents.nix ];

  # `/` is a fresh subvolume on every boot
  boot.initrd.systemd.services.rollback-root = {
    description = "Replace the root subvolume with an empty one";
    wantedBy = [ "initrd.target" ];
    requires = [ "${utils.escapeSystemdPath rootDevice}.device" ];
    after = [ "${utils.escapeSystemdPath rootDevice}.device" ];
    before = [ "sysroot.mount" ];
    unitConfig.DefaultDependencies = "no";
    serviceConfig.Type = "oneshot";
    script = ''
      btrfs=${pkgs.btrfs-progs}/bin/btrfs
      mkdir -p /mnt
      mount -o subvol=/ ${rootDevice} /mnt

      delete_subvolume() {
        for nested in $($btrfs subvolume list -o "$1" | cut -f 9- -d ' '); do
          delete_subvolume "/mnt/$nested"
        done
        $btrfs subvolume delete "$1"
      }

      if [ -e /mnt/root ]; then
        delete_subvolume /mnt/root
      fi
      $btrfs subvolume create /mnt/root
      umount /mnt
    '';
  };

  services.openssh.hostKeys = [
    {
      path = "/persist/etc/ssh/ssh_host_ed25519_key";
      type = "ed25519";
    }
    {
      path = "/persist/etc/ssh/ssh_host_mldsa44_ed25519_key";
      type = "mldsa44-ed25519";
    }
  ];

  # the usual paths too, so `ssh -i /etc/ssh/ssh_host_ed25519_key` works as
  # anyone would expect
  environment.etc = builtins.listToAttrs (
    map (key: {
      name = "ssh/${baseNameOf key.path}";
      value.source = key.path;
    }) config.services.openssh.hostKeys
  );

  fileSystems."/persist".neededForBoot = true;

  environment.persistence."/persist" = {
    hideMounts = true;
    directories = [
      "/var/lib/nixos" # uid/gid maps
      "/var/lib/systemd"
      "/var/log"
      "/var/lib/acme"
      "/var/lib/fail2ban"
      "/var/lib/NetworkManager"
      "/etc/NetworkManager/system-connections"
      "/var/db/sudo/lectured" # else sudo re-lectures on the first call each boot
      "/var/lib/headscale" # its keys and who has joined
      # mailserver
      "/var/dkim"
      "/var/lib/dovecot"
      "/var/lib/postfix"
      "/var/lib/rspamd"
      "/var/lib/redis-rspamd"
    ];
    files = [
      "/etc/machine-id"
    ];
  };
}
