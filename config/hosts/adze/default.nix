# adze, which people use
{
  config,
  lib,
  pkgs,
  modulesPath,
  username,
  apps,
  private,
  ...
}:
let
  # everything on the encrypted disk is one filesystem and wants the same
  # compression
  compressed = [ "compress=zstd" ];
in
{
  imports = [
    (modulesPath + "/installer/scan/not-detected.nix")
    ../../nixos/common.nix
    ../../nixos/persist.nix
  ];

  networking.hostName = "adze";

  services.resolved = {
    enable = true;
    settings.Resolve.DNSOverTLS = "true";
  };
  networking.nameservers = [ "1.1.1.1" ];

  # the networks adze visits often drop port 22 (nothing comes back after the
  # connect), so root's ssh to eridu, which nix-daemon's substituter runs, goes
  # through stunnel like the operator's does
  programs.ssh.extraConfig = ''
    Host eridu.foo eridu.systems
      ProxyCommand ${lib.getExe apps.tls-proxy} %h 1025
  '';

  # sshuttle is disabled by default since eridu is very slow, started/stopped if needed
  systemd.services.sshuttle-vpn = {
    description = "sshuttle transparent proxy VPN";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    wantedBy = [ ];
    path = [ pkgs.sshuttle ];
    unitConfig.StartLimitIntervalSec = 0;
    serviceConfig = {
      Type = "simple";
      Environment = "SSH_AUTH_SOCK=/run/user/1000/ssh-agent";
      ExecStart = "${pkgs.sshuttle}/bin/sshuttle --dns -r ${username}@eridu.systems 0/0 -e \"${apps.openssh}/bin/ssh\"";
      Restart = "always";
      RestartSec = "10s";
    };
  };

  services.logind.settings.Login.HandleLidSwitch = "suspend";

  # systemd-backlight restores whatever level the keyboard backlight had at
  # shutdown, so turning it on has to come after that.
  systemd.services.kbd-backlight =
    let
      restore = "systemd-backlight@leds:tpacpi::kbd_backlight.service";
    in
    {
      description = "Turn on the keyboard backlight";
      after = [ restore ];
      wantedBy = [ restore ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${apps.brightnessctl}/bin/brightnessctl --device=tpacpi::kbd_backlight set 100%";
      };
    };

  # Suspending on its own leaves the unlocked session on screen for whoever
  # opens the lid, so lock first. swaylock's -f only forks once the lock
  # surface is actually up, so ordering this before sleep.target is enough.
  # The unit runs outside the session and so has to name the runtime dir and
  # the wayland socket itself; the uid is not known at eval time, and
  # wayland-1 is what niri takes as the only compositor here.
  systemd.services.lock-before-sleep = {
    description = "Lock the screen before sleeping";
    before = [ "sleep.target" ];
    wantedBy = [ "sleep.target" ];
    # swaylock-plugin starts the wallpaper program with posix_spawnp("sh"),
    # and system units get systemd's own minimal PATH, which has no shell.
    # It misreads the resulting spawn failure as success, so the plugin
    # silently never runs and the lock screen stays a flat fallback fill.
    path = [ pkgs.bash ];
    # niri keeps the screen locked when the locker dies, and only another locker can unlock it then
    startLimitIntervalSec = 0;
    serviceConfig = {
      Restart = "on-failure";
      RestartSec = 1;
      Type = "forking";
      User = username;
      ExecStart = pkgs.writeShellScript "lock-before-sleep" ''
        export XDG_RUNTIME_DIR=/run/user/$(${pkgs.coreutils}/bin/id -u)
        export WAYLAND_DISPLAY=wayland-1
        exec ${apps.swaylock-plugin}/bin/swaylock-plugin -f
      '';
    };
  };

  # screen is high-DPI, default console mode is too small
  boot.loader.systemd-boot.consoleMode = "2";

  boot.initrd.availableKernelModules = [
    "xhci_pci"
    "nvme"
    "usb_storage"
    "sd_mod"
  ];
  # Load KMS in the initrd so the framebuffer is at its final resolution before
  # systemd-vconsole-setup picks the console font; otherwise i915 takes over the
  # console later and the kernel reverts to its built-in 16x32 strike.
  boot.initrd.kernelModules = [ "i915" ];
  boot.kernelModules = [ "kvm-intel" ];
  hardware.cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  # The disk is declared, not described: disko renders the `fileSystems`,
  # `boot.initrd.luks.devices` and `swapDevices` entries from this, so the
  # layout is stated once and the installer and the running system read the
  # same fact. Changing it does not change the disk.
  disko.devices.disk.main = {
    type = "disk";
    device = private.disks.adze;
    content = {
      type = "gpt";
      partitions = {
        ESP = {
          size = "512M";
          type = "EF00";
          content = {
            type = "filesystem";
            format = "vfat";
            mountpoint = "/boot";
            mountOptions = [
              "fmask=0077"
              "dmask=0077"
            ];
          };
        };
        luks = {
          size = "100%";
          content = {
            type = "luks";
            name = "cryptroot";
            content = {
              type = "btrfs";
              subvolumes = {
                # replaced by a snapshot of @root-blank on every boot, which is
                # taken by hand at install time and so is not named here
                "@root".mountpoint = "/";
                "@nix" = {
                  mountpoint = "/nix";
                  mountOptions = compressed ++ [ "noatime" ];
                };
                "@persist" = {
                  mountpoint = "/persist";
                  mountOptions = compressed;
                };
                "@log" = {
                  mountpoint = "/var/log";
                  mountOptions = compressed;
                };
              };
            };
          };
        };
      };
    };
  };

  # journald and anything reading a persisted path start before local-fs, so
  # these two have to be mounted in the initrd
  fileSystems."/persist".neededForBoot = true;
  fileSystems."/var/log".neededForBoot = true;

  # DON'T CHANGE THIS IT'S IMPORTANT!!!!!
  system.stateVersion = "26.05"; # Did you read the comment?
}
