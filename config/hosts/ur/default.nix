# ur, where the agents run (nixos/agents-host.nix). Its disk and hardware are in the input private. It builds for nobody else. Installed from
# the ISO of `nix build .#config.ur-installer-iso` (hosts/ur/installer.nix).
{
  config,
  lib,
  private,
  username,
  ...
}:
{
  imports = [
    private.ur
    ../../nixos/base.nix
    ../../nixos/persist.nix
    ../../nixos/deploy
    ../../nixos/backup.nix
    ../../nixos/ledger-copies.nix
    (import ../../nixos/gc-when-low.nix {
      below = 40;
      until = 80;
    })
  ];

  networking.hostName = "ur";
  # the options' manual takes a tenth of the evaluation
  documentation.nixos.enable = false;
  eridu.uids = {
    ${username} = 1001;
    sudoer = 1003;
  };
  # a lease may be late after a boot, and NetworkManager would give up on it
  networking.networkmanager.settings = {
    main.autoconnect-retries-default = 0;
    connection-wired = {
      match-device = "type:ethernet";
      "ipv4.dhcp-timeout" = 2147483647; # never
    };
  };

  hardware.enableRedistributableFirmware = true;

  fileSystems."/persist".neededForBoot = true;
  fileSystems."/var/log".neededForBoot = true;

  zramSwap = {
    enable = true;
    memoryPercent = 50;
  };
  boot.kernel.sysctl = {
    "vm.page-cluster" = 0;
    "vm.swappiness" = 100;
    "vm.watermark_boost_factor" = 0;
    "vm.watermark_scale_factor" = 125;
  };
  powerManagement.cpuFreqGovernor = "performance";
  boot.tmp.useTmpfs = true;

  # pieces of the agents' memories, which no service uses
  systemd.tmpfiles.rules = [
    "z /data/judge 0700 root root -"
    "z /data/merkavah-v2 0700 root root -"
  ];

  services.publish.remotes = [
    "public-git@eridu:/data/public-git/monorepo.git"
    "git@github.com:eridu-systems/monorepo.git"
  ];

  # What it has to build itself, as mattock is off or full: the memory is the agents'
  nix.settings.max-jobs = 2;
  systemd.services.nix-daemon.serviceConfig = {
    MemoryMax = "4G";
    MemorySwapMax = 0;
  };

  # closing a lid or an idle login must not suspend it
  services.logind.settings.Login = {
    HandleLidSwitch = "ignore";
    HandleLidSwitchExternalPower = "ignore";
    HandleLidSwitchDocked = "ignore";
  };

  environment.persistence."/persist".directories = [
    # as on eridu: the agents' state and what their services keep
    "/data"
  ]
  ++ lib.optional (config.users.users ? agent) {
    # the agents' checkouts, kept so that their builds stay incremental
    directory = config.users.users.agent.home;
    user = "agent";
    group = config.users.users.agent.group;
    mode = "0700";
  };

  system.stateVersion = "26.05";
}
