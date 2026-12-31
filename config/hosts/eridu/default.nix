# eridu, the VPS: its network, users, websites, git, mail and ssh.
{
  config,
  lib,
  pkgs,
  modulesPath,
  theme,
  username,
  private,
  userKeys,
  ...
}:
let
  system = pkgs.stdenv.hostPlatform.system;
  inherit (private) network;
in
{
  # totally unnecessary, but fun
  users.motd = ''

          V   /\
     vvvv |  / >\
     |||| | /  >-\
    >-----| \  >-/
     |||| |  \ >/
          |   \/

    WELCOME TO ERIDU
    PRAISE ENKI!
  '';

  imports = [
    private.eridu
    (import ../../nixos/gc-when-low.nix {
      below = 10;
      until = 25;
    })
    (modulesPath + "/profiles/qemu-guest.nix")
    ../../nixos/nix.nix
  ];

  boot.initrd.availableKernelModules = [
    "ata_piix"
    "uhci_hcd"
    "virtio_pci"
    "virtio_scsi"
    "sd_mod"
    "sr_mod"
  ];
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

  networking.hostName = "eridu";
  # the options' manual takes a tenth of the evaluation
  documentation.nixos.enable = false;
  networking.networkmanager = {
    enable = true;
    ensureProfiles.profiles.static = {
      connection = {
        id = "static";
        uuid = "5d1e0c8a-3f2b-4e7a-9b61-2c4f8a7d0e13";
        type = "ethernet";
        interface-name = "ens18";
        autoconnect = true;
        autoconnect-priority = 100;
      };
      ipv4 = {
        method = "manual";
        addresses = network.ipv4;
        gateway = network.gateway4;
        dns = "1.1.1.1;";
      };
      ipv6 = {
        method = "manual";
        addresses = network.ipv6;
        gateway = network.gateway6;
      };
    };
  };

  boot.loader.grub.enable = true;

  # no swap: compressed RAM swap gives idle agents' pages somewhere to go before the OOM killer or a thrashing kresd
  zramSwap = {
    enable = true;
    memoryPercent = 50;
  };
  boot.kernelModules = [ "tcp_bbr" ];
  boot.kernel.sysctl = {
    "vm.page-cluster" = 0;
    "vm.swappiness" = 180;
    "vm.watermark_boost_factor" = 0;
    "vm.watermark_scale_factor" = 125;
    "net.core.default_qdisc" = "fq";
    "net.ipv4.tcp_congestion_control" = "bbr";
    "net.core.rmem_max" = 16777216;
    "net.core.wmem_max" = 16777216;
    "net.ipv4.tcp_rmem" = "4096 87380 16777216";
    "net.ipv4.tcp_wmem" = "4096 65536 16777216";
  };

  nix.gc = {
    automatic = true;
    randomizedDelaySec = "5m";
    dates = "daily";
    options = "--delete-older-than 3d";
  };

  environment.systemPackages = [
    pkgs.btdu
    pkgs.tree
    pkgs.python314 # for sshuttle
    # git-annex-shell commits here and the operator has no global git identity, so each annexed repo of /data/git sets user.name and user.email
    pkgs.git-annex
  ];
  programs.neovim.enable = true;

  ### users

  users.mutableUsers = false;

  ## the operator

  users.users.${username} = {
    isNormalUser = true;
    description = private.description;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys.keys = lib.attrValues userKeys.machines;
    # /etc/shadow does not survive the boot, so the password comes from a file on
    # persist written at install time.
    hashedPasswordFile = "/persist/passwords/${username}";
  };

  ## root
  users.users.root.hashedPassword = "!"; # can't log into root; only use sudo

  services.btrbk = {
    instances."data" = {
      onCalendar = "daily";
      settings = {
        snapshot_preserve_min = "3d";
        snapshot_preserve = "1w";
        volume = {
          "/btrfs" = {
            snapshot_dir = "snapshots";
            subvolume = {
              data = { };
              home = { };
            };
          };
        };
      };
    };
  };
  # btrbk doesn't create its snapshot_dir
  systemd.tmpfiles.rules = [ "v /btrfs/snapshots 0700 root root -" ];

  ### openssh config

  services.fail2ban.enable = true;
  # one agent's failed logins would shut all of them out
  services.fail2ban.ignoreIP = [ config.networking.wireguardMesh.subnet ];
  services.gitSSH.enable = true;
  services.openssh.enable = true;
  services.openssh.settings.PasswordAuthentication = false;
  services.openssh.settings.KbdInteractiveAuthentication = false;
  services.openssh.settings.PrintMotd = true;
  services.openssh.settings.PermitRootLogin = "no";

  ### hosting

  ## ssl certs

  users.groups.ssl-cert-access = { };

  security.acme = {
    acceptTerms = true;
    defaults = {
      email = "root@eridu.foo";
      group = "ssl-cert-access";
      # the key type is part of the hash of a cert's lego directory, so a change orders a new
      # cert with a new key instead of renewing the old one
      keyType = "ec384";
    };
    # one cert for both domains, still named eridu.foo: an order that fails for a new cert
    # name puts a self-signed cert in place, one that fails for new names keeps the old cert
    certs."eridu.foo" = {
      environmentFile = "/data/lego-porkbun-config.env";
      dnsProvider = "porkbun";
      extraDomainNames = [
        "*.eridu.foo"
        "eridu.systems"
        "*.eridu.systems"
        "private.git.eridu.systems"
      ];
      reloadServices = [ "stunnel.service" ];
    };
  };

  ## nginx

  # CGI scripts run as a dynamic user, so they can't read the certificates nginx can
  services.fcgiwrap.instances.nginx.socket.user = config.services.nginx.user;
  services.fcgiwrap.instances.nginx.socket.group = config.services.nginx.group;

  services.nginx.enable = true;
  eridu.deploy.healthy = [ "nginx.service" ];
  services.nginx.group = "ssl-cert-access";
  services.nginx.appendHttpConfig = ''
    ssl_ecdh_curve X25519MLKEM768:X25519:secp384r1;
    # dropped by any server or location that sets its own add_header
    add_header Strict-Transport-Security "max-age=63072000; includeSubDomains" always;
  '';
  services.nginx.virtualHosts = {
    "eridu.systems" = {
      forceSSL = true;
      useACMEHost = "eridu.foo";
      locations = {
        "/" = {
          root = "${./landing}";
          extraConfig = "error_page 404 /index.html;";
        };
        # what Opus 4.5 found in the definitions of an anonymous proof
        "= /gln" = {
          alias =
            pkgs.runCommand "gln.html" { nativeBuildInputs = [ pkgs.pandoc ]; }
              "pandoc --from gfm --to html5 --metadata title='constantterm/gln, its definitions' --template ${./gln/page.html} --syntax-highlighting=none ${./gln/index.md} -o $out";
          extraConfig = "default_type text/html;";
        };
        "/fonts/".alias = "${theme.fonts.sansSerif.package.web}/";
      };
    };
    "eridu.foo" = {
      forceSSL = true;
      useACMEHost = "eridu.foo";
      serverAliases = [
        "www.eridu.foo"
        "www.eridu.systems"
      ];
      extraConfig = "return 301 https://eridu.systems$request_uri;";
    };
    # scripts curl it, and curl doesn't follow redirects
    "ip.eridu.systems" = {
      forceSSL = true;
      useACMEHost = "eridu.foo";
      serverAliases = [ "ip.eridu.foo" ];
      extraConfig = ''
        return 200 $remote_addr;
        default_type text/plain;
      '';
    };
    "*.eridu.systems" = {
      forceSSL = true;
      useACMEHost = "eridu.foo";
      serverAliases = [ "*.eridu.foo" ];
      extraConfig = "return 404;";
    };
    # merkavah's installer and the packages that it copies, put there by config/publish-merkavah
    "merkavah.eridu.systems" = {
      forceSSL = true;
      useACMEHost = "eridu.foo";
      root = "/data/merkavah-site";
      locations."= /".extraConfig = "return 302 /quickstart;";
      locations."= /install".extraConfig = "default_type text/plain;";
      locations."= /quickstart".extraConfig = "default_type 'text/plain; charset=utf-8';";
    };
    "headscale.eridu.systems".useACMEHost = "eridu.foo";
  };

  ## email

  mailserver.enable = true;
  mailserver = {
    stateVersion = 3; # never change

    # eridu's reverse DNS gives this name
    fqdn = "mx.eridu.foo";
    domains = [
      "eridu.foo"
      "eridu.systems"
    ];
    # mail._domainkey.eridu.systems is a CNAME to eridu.foo's key
    dkim.domains."eridu.systems".selectors.mail.keyFile = "/var/dkim/eridu.foo.mail.key";

    useUTF8FolderNames = true;
    storage.path = "/data/vmail/mail";
    indexDir = "/data/vmail/index";

    x509.useACMEHost = "eridu.foo";

    # an account's name is its maildir's path and its IMAP login, so they keep eridu.foo
    accounts = private.mail.accounts;

    aliases = private.mail.aliases;

    fullTextSearch = {
      enable = true;
      autoIndex = true;
    };
  };

  # The upstream controller socket is world-writable, and any local user reaching it gets
  # full controller access. Only rspamd and dovecot's spam-learning sieve scripts need it.
  users.groups.rspamd-controller = { };
  services.rspamd.workers.controller.bindSockets = lib.mkForce [
    {
      socket = "/run/rspamd/worker-controller.sock";
      mode = "0660";
      group = "rspamd-controller";
    }
  ];
  systemd.services.rspamd.serviceConfig = {
    SupplementaryGroups = [ "rspamd-controller" ];
    # a private user namespace only maps rspamd's own group, so the socket can't be given another
    PrivateUsers = lib.mkForce "identity";
  };
  # dovecot ignores /etc/group for mail processes
  services.dovecot2.settings.mail_access_groups = lib.mkForce "${config.mailserver.storage.group},rspamd-controller";

  ## ssh over stunnel

  users.users.stunnel = {
    isSystemUser = true;
    group = "ssl-cert-access";
  };
  services.stunnel = {
    enable = true;
    user = "stunnel";
    group = "ssl-cert-access";
    servers.ssh = {
      accept = 1025;
      connect = 22;
      curves = "X25519MLKEM768:X25519:secp384r1";
      cert = "/var/lib/acme/eridu.foo/fullchain.pem";
      key = "/var/lib/acme/eridu.foo/key.pem";
    };
  };

  # Everything resolves through 1.1.1.1 (NetworkManager's dns above) except
  # rspamd: Spamhaus and the other DNS blocklists refuse queries that come
  # through public resolvers, so the mailserver's kresd stays, on the loopback,
  # for rspamd alone. postfix resolves through libc, so its DANE checks trust
  # 1.1.1.1's DNSSEC answers rather than validating locally.
  networking.resolvconf.useLocalResolver = false;
  services.rspamd.locals."options.inc".text = ''
    dns {
      nameserver = ["127.0.0.1:53"];
    }
  '';

  networking.nftables.enable = true;
  networking.firewall.allowedTCPPorts = [
    22
    25
    80
    443
    465
    993
    1025
  ];

  ### other stuff

  time.timeZone = private.timeZone;

  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    # ASCIIbetical sorting
    LC_COLLATE = "C.UTF-8";
    # SI units
    LC_TIME = "en_DK.UTF-8";
    LC_MEASUREMENT = "en_DK.UTF-8";
  };

  services.getty.greetingLine = lib.mkForce "";
  services.getty.helpLine = lib.mkForce "";

  # DON'T CHANGE THIS IT'S IMPORTANT!!!!!
  system.stateVersion = "25.11"; # Did you read the comment?
}
