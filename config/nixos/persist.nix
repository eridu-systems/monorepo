# A host importing this keeps nothing it is not told to. On every boot the root
# subvolume of each filesystem in `persist.wiped` is replaced by a blank
# snapshot, so the operator's home and everything under / are gone by the time the login
# prompt appears. What survives is what this file (and the host's own
# `environment.persistence` entries) names, held on a `persist` subvolume that
# is not wiped and bind-mounted back into place. Adding a program that keeps
# state worth keeping means adding it here. The root filesystem's subvolume is
# @root (with @root-blank beside it); the others are named by the host.
# The blank snapshots are taken by hand at install: without @root-blank the
# machine doesn't boot.
{
  config,
  lib,
  pkgs,
  utils,
  username,
  ...
}:
let
  # Moves the subvolume aside into old_roots and recreates it from its blank.
  # The old root is kept for 30 days, the only way back to something the
  # persist lists forgot.
  wipeScript = device: subvolume: ''
    # a directory of its own, as the wipes of several filesystems run at once
    top=/run/wipe/${subvolume}
    mkdir -p "$top"
    mount ${device} "$top"

    # btrfs will not delete a subvolume that still contains subvolumes, and a
    # root that has been running for a while contains plenty. A subvolume
    # path can hold a space, so the split is on newlines only.
    IFS=$'\n'
    delete_subvolume_recursively() {
      local sub
      for sub in $(btrfs subvolume list -o "$1" | cut -f 9- -d ' '); do
        delete_subvolume_recursively "$top/$sub"
      done
      btrfs subvolume delete "$1"
    }

    # Keep the root that is being replaced, so that state which turns out to
    # have been missing from the lists below can still be fetched out of it.
    # A month is long enough to notice something is gone.
    # Its age counts from here: untouched, its mtime is still the blank's.
    if [ -e $top/${subvolume} ]; then
      mkdir -p $top/old_roots
      touch $top/${subvolume}
      mv -T $top/${subvolume} "$top/old_roots/${subvolume}-$(date +%Y-%m-%d_%H:%M:%S)"
    fi
    now=$(date +%s)
    for old in $top/old_roots/*; do
      [ -e "$old" ] || continue
      if [ $((now - $(stat -c %Y "$old"))) -gt $((30 * 24 * 3600)) ]; then
        delete_subvolume_recursively "$old"
      fi
    done

    btrfs subvolume snapshot $top/${subvolume}-blank $top/${subvolume}
    umount $top
  '';

  deviceOf = mountpoint: config.fileSystems.${mountpoint}.device;
  deviceUnit = mountpoint: "${utils.escapeSystemdPath (deviceOf mountpoint)}.device";
  mountUnit = mountpoint: "${utils.escapeSystemdPath mountpoint}.mount";

  # / is wiped in the initrd, before it is mounted. Every other filesystem is
  # unlocked after / is up (from a keyfile on @persist), so its wipe runs in a
  # unit after the device and before the mount.
  wipeUnit = mountpoint: subvolume: {
    requires = [ (deviceUnit mountpoint) ];
    after = [ (deviceUnit mountpoint) ];
    serviceConfig.Type = "oneshot";
    script = wipeScript (deviceOf mountpoint) subvolume;
  };
in
{
  imports = [ ./persist-contents.nix ];

  options.persist.wiped = lib.mkOption {
    type = lib.types.attrsOf lib.types.str;
  };

  config = {
    persist.wiped."/" = "@root";

    boot.initrd.systemd.services.rollback = wipeUnit "/" config.persist.wiped."/" // {
      description = "Roll / back to a blank snapshot";
      wantedBy = [ "initrd.target" ];
      before = [ "sysroot.mount" ];
      # a default-dependencies unit would be ordered after the mounts it exists
      # to run before
      unitConfig.DefaultDependencies = "no";
    };

    # NixOS lets an activation that died pass as finished; without this file, one of its last, systemd refuses the root
    boot.initrd.systemd.services.initrd-nixos-activation.serviceConfig.ExecStartPost =
      "/bin/test -L /sysroot/etc/os-release";

    systemd.services = lib.mapAttrs' (
      mountpoint: subvolume:
      lib.nameValuePair "wipe-${utils.escapeSystemdPath mountpoint}" (
        wipeUnit mountpoint subvolume
        // {
          description = "Replace ${subvolume} with a blank snapshot";
          # mount and umount are util-linux's, which a service's default path
          # lacks
          path = [
            pkgs.btrfs-progs
            pkgs.coreutils
            pkgs.util-linux
          ];
          before = [ (mountUnit mountpoint) ];
          # wanted, not required: a wipe that fails leaves the old contents
          # mounted and the machine booting, rather than stopping the boot
          wantedBy = [ (mountUnit mountpoint) ];
          # the mount is ordered before local-fs.target, which comes before
          # sysinit.target, after which a default-dependencies service runs
          unitConfig.DefaultDependencies = "no";
        }
      )
    ) (removeAttrs config.persist.wiped [ "/" ]);

    # /etc/shadow does not survive the boot, so the password comes from a file on
    # @persist written at install time.
    users.mutableUsers = false;
    users.users.${username}.hashedPasswordFile = "/persist/passwords/${username}";
    users.users.root.hashedPassword = "!"; # can't log into root; only use sudo

    # generated straight onto @persist rather than bind-mounted back, so the
    # fingerprint this host answers with stays the same across boots
    services.openssh.hostKeys = [
      {
        path = "/persist/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
      {
        path = "/persist/etc/ssh/ssh_host_mldsa44_ed25519_key";
        type = "mldsa44-ed25519";
      }
      {
        path = "/persist/etc/ssh/ssh_host_rsa_key";
        type = "rsa";
        bits = 4096;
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

    environment.persistence."/persist" = {
      hideMounts = true;
      directories = [
        "/var/lib/nixos" # the uid/gid map; without it accounts renumber
        "/var/lib/systemd" # random seed, timer stamps, coredumps
        "/var/lib/NetworkManager" # leases and seen-bssids
        "/etc/NetworkManager/system-connections" # the wifi passwords
        "/var/lib/tailscale" # the machine's key; without it, mesh-join again (tailnet.nix)
        "/var/db/sudo/lectured" # else sudo re-lectures on the first call each boot
        "/var/log/journal" # the record of what Patricia ran as root (nixos/logins.nix)
      ];
      # journald keys its logs by this, and NetworkManager derives a stable
      # client id from it
      files = [ "/etc/machine-id" ];

      # the desktop's are in nixos/common.nix
      users.${username}.directories = [
        {
          directory = ".ssh";
          mode = "0700";
        }
      ];
    };

    systemd.tmpfiles.rules = [ "d /persist/home/${username} 0700 ${username} users -" ];

    environment.systemPackages = [ pkgs.btrfs-progs ];
  };
}
