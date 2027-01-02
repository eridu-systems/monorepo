# the desktop
{
  config,
  lib,
  modulesPath,
  pkgs,
  username,
  homeDir,
  agentsHost,
  llamaCpp,
  private,
  ...
}:
let
  # every btrfs subvolume wants the same compression (must be on @root too, since btrfs reads compress= from the first mount)
  compressed = [
    "compress=zstd:1"
    "noatime"
  ];

  # one random key opens the bulk drive. It is made at install time (a copy
  # in /tmp for disko to format with), kept on the encrypted @persist, and
  # read by crypttab once / is up.
  bulkKey = {
    installPath = "/tmp/bulk.key";
    runPath = "/persist/keys/bulk.key";
  };

  # Asleep, llama-server keeps the prompts it saved in RAM, though waking discards them; the patch frees them.
  # On an update of llama.cpp, check whether destroy() in tools/server/server-context.cpp clears `slots` and
  # `prompt_cache` by itself (then drop the patch), and that nothing reads them while the server sleeps.
  llamaServer = llamaCpp.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [
      ./llama-cpp-sleep.patch
      ./llama-cpp-spirv-cache.patch
    ];
  });

  # every build of llama.cpp keeps its compiled shaders apart
  llamaCache = "llama-server/${baseNameOf llamaServer}";

  llamaModelsPreset = pkgs.writeText "llama-models.ini" private.llamaModels;

in
{
  imports = [
    (modulesPath + "/installer/scan/not-detected.nix")
    ../../nixos/common.nix
    ../../nixos/persist.nix
    ../../nixos/builder.nix
    ../../nixos/backup.nix
    ../../nixos/deploy
    ../../nixos/desktop-first.nix
    ../../nixos/tpm-unlock.nix
    ../../nixos/merkavah-v3/away.nix
    ../../nixos/merkavah-v3/workers
    private.mattock
  ];

  networking.hostName = "mattock";
  eridu.uids = {
    agent = 1000;
    ${username} = 1001;
    sudoer = 1003;
  };
  # ur has it follow what is live there and on eridu
  eridu.deploy.user = "deploy";
  eridu.deploy.session.user = username;
  users.users.deploy.extraGroups = [ "systemd-journal" ];
  # max-jobs counts for each client of nix-daemon, this for all: 12 ghcs of 1.4 GB just fit in the budget
  nix.nrBuildUsers = 12;
  # one thread is always the desktop's
  systemd.slices."user-${toString config.eridu.uids.agent}".sliceConfig.AllowedCPUs = "1-19";

  # -- hardware, from nixos-generate-config --

  boot.initrd.availableKernelModules = [
    "xhci_pci"
    "ahci"
    "nvme"
    "usb_storage"
    "usbhid"
    "sd_mod"
  ];
  boot.initrd.kernelModules = [ "amdgpu" ];
  boot.kernelModules = [ "kvm-intel" ];
  hardware.cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  # Declared like adze's disk. Both drives have the same semantics: the
  # top level is wiped on every boot (persist.nix, see `persist.wiped` below),
  # `persist` is kept and backed up, and `persist/scratch` is kept and not
  # backed up. Both are LUKS: the passphrase unlocks the nvme in the
  # initrd, and the ssd is unlocked after / is up, from a keyfile on
  # @persist (see bulkKey). That is also why neither is `neededForBoot`.
  disko.devices.disk = {
    main = {
      type = "disk";
      device = private.disks.mattock;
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
              settings.bypassWorkqueues = true;
              content = {
                type = "btrfs";
                subvolumes = {
                  # replaced by a snapshot of @root-blank on every boot, which is
                  # taken by hand at install time and so is not named here
                  "@root" = {
                    mountpoint = "/";
                    mountOptions = compressed;
                  };
                  "@nix" = {
                    mountpoint = "/nix";
                    mountOptions = compressed;
                  };
                  "@persist" = {
                    mountpoint = "/persist";
                    mountOptions = compressed;
                  };
                  # btrbk's snapshots of @persist, nested so that each snapshot
                  # leaves the others out
                  "@persist/.btrbk" = { };
                  # kept but not backed up: nested, so that @persist's snapshots
                  # leave it out
                  "@persist/scratch" = { };
                  "@log" = {
                    mountpoint = "/var/log";
                    mountOptions = compressed;
                  };
                  "@swap" = {
                    mountpoint = "/.swap";
                    swap.swapfile.size = "8G";
                  };
                };
              };
            };
          };
        };
      };
    };

    # fast bulk storage. Its blank (@ssd-blank) is made by hand at install time,
    # as @root-blank is.
    ssd = {
      type = "disk";
      device = private.disks.mattock-ssd;
      content = {
        type = "gpt";
        partitions.luks = {
          size = "100%";
          content = {
            type = "luks";
            name = "cryptssd";
            settings.keyFile = bulkKey.installPath;
            initrdUnlock = false;
            content = {
              type = "btrfs";
              subvolumes = {
                "@ssd" = {
                  mountpoint = "/ssd";
                  mountOptions = compressed;
                };
                "@ssd-persist" = {
                  mountpoint = "/ssd/persist";
                  mountOptions = compressed;
                };
                "@ssd-persist/.btrbk" = { };
                # what can be fetched or rebuilt again; nested, so that
                # @ssd-persist's snapshots and backups leave it out
                "@ssd-persist/scratch" = { };
                # btrbk's backups of /persist
                "@ssd-persist/scratch/btrbk" = { };
              };
            };
          };
        };
      };
    };
  };

  environment.etc.crypttab.text =
    let
      partition = disk: config.disko.devices.disk.${disk}.content.partitions.luks.content;
    in
    ''
      ${(partition "ssd").name} ${(partition "ssd").device} ${bulkKey.runPath} discard,no-read-workqueue,no-write-workqueue
    '';

  # journald and anything reading a persisted path start before local-fs, so
  # these have to be mounted in the initrd
  fileSystems."/persist".neededForBoot = true;
  fileSystems."/var/log".neededForBoot = true;

  tpmUnlock.volumeKeyID = private.disks.mattockVolumeKeyID;
  # the firmware doesn't log that it starts a boot program, for which Lanzaboote would refuse the policy
  boot.lanzaboote.measuredBoot.upstreamStaticMeasurements = lib.mkForce [
    "500-separator.pcrlock.d/300-0x00000000.pcrlock"
  ];
  # what its policy is made from
  environment.persistence."/persist".directories = [
    config.boot.lanzaboote.measuredBoot.pcrlockDirectory
  ];

  persist.wiped = {
    "/ssd" = "@ssd";
  };

  # compressed swap in RAM, used before the swapfile (higher priority): GHC's
  # heaps compress well, so memory pressure from builds slows them down
  # instead of reaching the MemoryMax kills (nixos/base.nix, nixos/logins.nix)
  zramSwap = {
    enable = true;
    memoryPercent = 50;
    algorithm = "lz4";
  };
  boot.kernel.sysctl = {
    "vm.page-cluster" = 0;
    "vm.swappiness" = 100;
    "vm.watermark_boost_factor" = 0;
    "vm.watermark_scale_factor" = 125;
  };
  boot.tmp.useTmpfs = true;

  services.btrbk.instances.backup = {
    onCalendar = "daily";
    settings = {
      snapshot_preserve_min = "2d";
      snapshot_preserve = "7d";
      target_preserve_min = "no";
      target_preserve = "7d 4w";
      subvolume = {
        "/persist" = {
          snapshot_dir = "/persist/.btrbk";
          target = "/ssd/persist/scratch/btrbk";
        };
        # on the same disk, so these only undo deletions; the offsite backup
        # covers the disk itself
        "/ssd/persist".snapshot_dir = "/ssd/persist/.btrbk";
      };
    };
  };

  # too big for @persist, and nothing worth backing up
  environment.persistence."/ssd/persist/scratch" = {
    hideMounts = true;
    directories = [
      # agents' checkouts, kept so that their builds stay incremental
      {
        directory = config.users.users.agent.home;
        user = "agent";
        group = config.users.users.agent.group;
        mode = "0700";
      }
      # ci's home: what CI's flake checks fetched
      {
        directory = "/var/cache/ci";
        user = "ci";
        group = "ci";
        mode = "0700";
      }
    ];
  };
  systemd.tmpfiles.rules = [ "d /ssd/persist/scratch/home/${username} 0700 ${username} users -" ];

  networking.useDHCP = lib.mkDefault true;

  # -- the rest --

  # llama-server answers on the mesh alone, where the firewall lets only the agents' machine reach it
  networking.wireguardMesh.tcpPortsFrom.${agentsHost} = [ 8080 ];

  # the model files are downloaded by hand into /persist/models, a nested subvolume
  # so btrbk leaves them out
  systemd.services.llama-server = {
    description = "llama.cpp router serving local model presets on port 8080";
    after = [ "wireguard-wg0.service" ];
    environment = {
      GGML_VK_SPIRV_CACHE = "%C/${llamaCache}";
      XDG_CACHE_HOME = "%C/${llamaCache}";
      # a scheduler for each shape of batch takes hundreds of MB of host memory
      LLAMA_GRAPH_ARENAS_DISABLE = "1";
    };
    serviceConfig = {
      DynamicUser = true;
      CacheDirectory = llamaCache;
      SupplementaryGroups = [
        "video"
        "render"
      ];
      Restart = "on-failure";
      Nice = 10;
      ExecStart = lib.escapeShellArgs [
        (lib.getExe' llamaServer "llama-server")
        "--models-preset"
        (toString llamaModelsPreset)
        "--models-max"
        "1"
        "--host"
        config.networking.wireguardMesh.address
        "--port"
        "8080"
      ];
    };
  };

  services.hardware.openrgb.enable = true;

  systemd.services.openrgb-off = {
    description = "Turn off all OpenRGB devices once the server is up";
    after = [ "openrgb.service" ];
    requires = [ "openrgb.service" ];
    partOf = [ "openrgb.service" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      openrgb=${lib.getExe config.services.hardware.openrgb.package}
      for _ in $(seq 1 30); do
        if "$openrgb" --client 127.0.0.1:6742 --list-devices >/dev/null 2>&1; then
          exec "$openrgb" --client 127.0.0.1:6742 -c 000000
        fi
        sleep 1
      done
      exit 1
    '';
  };

  # DON'T CHANGE THIS IT'S IMPORTANT!!!!!
  system.stateVersion = "26.05"; # Did you read the comment?
}
