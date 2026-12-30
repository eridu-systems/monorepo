# What every machine of the operator's has, a headless one included: nix and its cache,
# the boot loader, network, locale, ssh and the operator's login. nixos/common.nix adds
# the desktop.
{
  username,
  private,
  config,
  lib,
  pkgs,
  ...
}:
let
  hostKeys = config.networking.wireguardMesh.hostKeys;
in
{
  imports = [
    ./boot-fallback.nix
    ./lifeline.nix
    ./logins.nix
    ./nix.nix
  ];

  boot.kernelModules = [ "tcp_bbr" ];
  boot.kernel.sysctl = {
    "net.core.default_qdisc" = "fq";
    "net.ipv4.tcp_congestion_control" = "bbr";
    "net.core.rmem_max" = 16777216;
    "net.core.wmem_max" = 16777216;
    "net.ipv4.tcp_rmem" = "4096 87380 16777216";
    "net.ipv4.tcp_wmem" = "4096 65536 16777216";
  };
  nix.gc = {
    automatic = true;
    dates = "weekly";
    randomizedDelaySec = "14m";
    options = "--delete-older-than 30d";
  };

  # Builds through the daemon (agents' `nix build` and `nix flake check`, and
  # the operator's own) get only idle CPU and IO time. Their memory is
  # build-budget.nix's to limit. Not systemd-oomd's: it kills a cgroup whole
  # under pressure, the daemon with every build on it. It watches only the
  # agents' slices (agents-oom.nix).
  nix.daemonCPUSchedPolicy = "idle";
  nix.daemonIOSchedClass = "idle";
  systemd.services.nix-daemon.serviceConfig.CPUWeight = 10;

  boot.kernelPackages = pkgs.linuxPackages_latest;
  boot.blacklistedKernelModules = [
    "nfnetlink_queue"
    "nft_queue"
    "nlmon"
    "cls_u32"
    "act_pedit"
    "act_mirred"
    "esp4"
    "xfrm_user"
    "sctp"
  ];

  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 10;
  # the kernel command line is otherwise editable at boot, e.g. to init=/bin/sh
  boot.loader.systemd-boot.editor = false;
  boot.loader.efi.canTouchEfiVariables = true;

  networking.networkmanager.enable = true;

  time.timeZone = private.timeZone;

  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    LC_COLLATE = "C.UTF-8";
    LC_TIME = "en_DK.UTF-8";
    LC_MEASUREMENT = "en_DK.UTF-8";
  };

  console.keyMap = "us";

  services.openssh.enable = true;
  # the mesh alone reaches it (wireguard.nix)
  services.openssh.openFirewall = false;
  services.openssh.settings.PasswordAuthentication = false;
  services.openssh.settings.KbdInteractiveAuthentication = false;
  services.openssh.settings.PermitRootLogin = "no";
  services.openssh.settings.AllowUsers = [ username ];

  # for whoever has no known_hosts of their own to have trusted it in: sshuttle
  programs.ssh.knownHosts."eridu.foo" = {
    extraHostNames = [ "eridu.systems" ];
    publicKey = hostKeys.eridu.mldsa44-ed25519;
  };
  programs.ssh.extraConfig = ''
    Host eridu.foo eridu.systems
      ConnectTimeout 15
      IdentityFile ${config.networking.wireguardMesh.loginKeyFile}
      IdentitiesOnly yes
  '';

  users.users.${username} = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    shell = pkgs.bashInteractive;
    openssh.authorizedKeys.keys = lib.attrValues private.userKeys.machines;
  };

  environment.systemPackages = [ pkgs.git ];
}
