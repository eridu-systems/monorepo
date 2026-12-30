# The live ISO that installs ur. It carries ur's system and the script that
# partitions the disk, takes the blank root snapshot persist.nix wipes back to,
# makes ur's ssh and WireGuard keys, keeps the network it was given, and installs. Connect with `nmtui`,
# then run `ur-install`; the operator's machines' keys let in over ssh as root meanwhile.
{
  lib,
  modulesPath,
  pkgs,
  ur,
  username,
  private,
  ...
}:
let
  target = ur.config;
  install = pkgs.writeShellApplication {
    name = "ur-install";
    runtimeInputs = [
      pkgs.btrfs-progs
      pkgs.coreutils
      pkgs.mkpasswd
      pkgs.openssh
      pkgs.util-linux
      pkgs.wireguard-tools
    ];
    text = ''
      disk=${target.disko.devices.disk.main.device}
      lsblk -o NAME,SIZE,MODEL,SERIAL "$disk"
      read -rp "Erase $disk and install ur on it? Type yes: " answer
      [ "$answer" = yes ] || exit 1
      if [ ! -v PASSWORD_HASH ]; then
        read -rsp "Password for ${username}: " password; echo
        PASSWORD_HASH=$(mkpasswd -m yescrypt -s <<<"$password")
      fi

      ${target.system.build.diskoScript}

      top=$(mktemp -d)
      mount -o subvol=/ /dev/disk/by-partlabel/disk-main-root "$top"
      btrfs subvolume snapshot -r "$top/@root" "$top/@root-blank"
      umount "$top"

      mkdir -p /mnt/persist/passwords /mnt/persist/etc/ssh
      mkdir -m 700 /mnt/persist/wireguard
      (umask 077; wg genkey >/mnt/persist/wireguard/wg0.key)
      (umask 077; echo "$PASSWORD_HASH" >/mnt/persist/passwords/${username})
      for type in ed25519 mldsa44-ed25519; do
        ssh-keygen -q -t $type -N "" -C root@ur -f /mnt/persist/etc/ssh/ssh_host_"$(tr - _ <<<"$type")"_key
      done
      if [ -d /etc/NetworkManager/system-connections ]; then
        mkdir -p /mnt/persist/etc/NetworkManager
        cp -a /etc/NetworkManager/system-connections /mnt/persist/etc/NetworkManager/
      fi

      nixos-install --system ${target.system.build.toplevel} --no-root-passwd --root /mnt

      echo
      echo "Installed. Send these three lines, for ur in host-keys.nix and mesh.nix of the repository private, then reboot:"
      cat /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub /mnt/persist/etc/ssh/ssh_host_mldsa44_ed25519_key.pub
      wg pubkey </mnt/persist/wireguard/wg0.key
    '';
  };
in
{
  imports = [ (modulesPath + "/installer/cd-dvd/installation-cd-minimal.nix") ];

  # the profile's overlay, for speech that this image doesn't have, would be another instance of nixpkgs
  nixpkgs.overlays = lib.mkForce [ ];

  image.fileName = "ur-installer.iso";
  isoImage.squashfsCompression = "zstd -Xcompression-level 6";
  isoImage.storeContents = [
    target.system.build.toplevel
    target.system.build.diskoScript
  ];

  boot.kernelParams = [
    "console=ttyS0,115200"
    "console=tty1"
  ];

  boot.kernelPackages = lib.mkForce pkgs.linuxPackages_latest;
  # the profile brings ZFS, whose module is rarely ready for the latest kernel
  boot.supportedFilesystems.zfs = lib.mkForce false;
  hardware.enableRedistributableFirmware = true;

  networking.wireless.enable = lib.mkForce false;
  networking.networkmanager.enable = true;

  services.openssh.settings.PasswordAuthentication = false;
  users.users.root.openssh.authorizedKeys.keys = lib.attrValues (private.userKeys).machines;

  system.build.ur-install = install;
  environment.systemPackages = [ install ];
}
