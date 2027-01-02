# config's part of the flake: the apps, the machines and their checks.
{
  self,
  flake-utils,
  nixpkgs,
  wrappers,
  disko,
  impermanence,
  lanzaboote,
  simple-nixos-mailserver,
  merkavah,
  kushim,
  relayer,
  hekhal,
  llama-cpp,
  ublock-origin-lite,
  ...
}@inputs:
let
  hackageInPieces = import ../nix/hackage-in-pieces.nix;
  program = import ../nix/program.nix pkgs;
  replumb = ../replumb;
  desktops = [
    "adze"
    "mattock"
  ];
  servers = [ "ur" ];
  # the machine that the agents run on, eridu or ur (nixos/agents-host.nix)
  agentsHost = "ur";
  # what this repository doesn't say, or the made-up values of ./example
  private = import inputs.private;
  inherit (private) username;
  # A text file with these values where it says @NAME@.
  fill =
    let
      values = {
        inherit (private)
          username
          nick
          discord
          discordServer
          ;
        agentsAddress = private.mesh.hosts.${agentsHost}.address;
        nammuPort = toString private.identities.agents.nammu.port;
      };
    in
    file:
    builtins.toFile (baseNameOf file) (
      builtins.replaceStrings (map (name: "@${name}@") (
        builtins.attrNames values
      )) (builtins.attrValues values) (builtins.readFile file)
    );
  homeDir = "/home/${username}";
  # kept outside this repo and rsynced between machines instead, since it
  # holds large files and private keys; paths under it are runtime
  # locations only, so nothing here checks that it exists
  syncdir = "${homeDir}/DOCUMENTS";
  # this machine's own private key, made by hand or, if missing, by
  # user-ssh-key.service (nixos/common.nix), and handed to ssh-agent by unlock-keys
  # (apps/vcs.nix); the public halves of every machine's are in the input private
  userKeyPath = "${homeDir}/.ssh/id_mldsa44_ed25519";
  # XDG user directories. There is no display manager, so nothing runs
  # xdg-user-dirs-update; the user-dirs.dirs in nixos/common.nix is rendered
  # from this, and the firefox download pref names userDirs.download, so the
  # browser and GLib agree and Firefox stops recreating ~/Downloads. Keys
  # uppercase to the XDG_*_DIR variable names.
  userDirs = {
    desktop = "${homeDir}/desktop";
    documents = "${homeDir}/documents";
    download = "${homeDir}/downloads";
    music = "${homeDir}/music";
    pictures = "${homeDir}/pictures";
    publicshare = "${homeDir}/public";
    templates = "${homeDir}/templates";
    videos = "${homeDir}/videos";
  };
  # what the agents and CI log in to the machines with (nixos/logins.nix, nixos/git-ssh.nix, nixos/builder.nix)
  inherit (private) loginKeys;

  # Two instances of nixpkgs for all the machines and tests, as each more costs an evaluation some 100 MB: a machine sets no `nixpkgs.config` or `nixpkgs.overlays` of its own.
  pkgs = import nixpkgs {
    system = "x86_64-linux";
    overlays = [
      hackageInPieces
      (import ./nixos/nixpkgs-fixes.nix)
    ];
  };
  # the desktops', which alone may have unfree packages
  desktopPkgs = import nixpkgs {
    system = "x86_64-linux";
    config.allowUnfree = true;
    overlays = [
      hackageInPieces
      (import ./nixos/nixpkgs-fixes.nix)
      # It reads cursor-blink-time but not cursor-blink, and maps anything under 100ms to 1200 rather than to Qt's "don't blink", which is 0.
      # qgnomeplatform-qt6 is an override of this one, so it inherits the fix.
      (_: prev: {
        qgnomeplatform = prev.qgnomeplatform.overrideAttrs (old: {
          postPatch = (old.postPatch or "") + ''
            substituteInPlace src/common/gnomesettings.cpp \
              --replace-fail \
                'getSettingsProperty<int>(QStringLiteral("cursor-blink-time"))' \
                '(g_settings_get_boolean(m_settings, "cursor-blink") ? getSettingsProperty<int>(QStringLiteral("cursor-blink-time")) : 0)' \
              --replace-fail \
                'if (cursorBlinkTime >= 100) {' \
                'if (cursorBlinkTime >= 100 || cursorBlinkTime == 0) {'
          '';
        });
      })
    ];
  };
  pkgsOf = host: if builtins.elem host desktops then desktopPkgs else pkgs;

  themeWith = pkgs: import ./lib/theme.nix { inherit pkgs private; };

  # what apps/ and nixos/ both get, so a fact lives in exactly one of them.
  # It is per host because the outputs are.
  env = host: {
    inherit
      private
      fill
      username
      homeDir
      syncdir
      userKeyPath
      userDirs
      loginKeys
      host
      ;
    theme = themeWith (pkgsOf host);
    color = import ./lib/color.nix { inherit (nixpkgs) lib; };
    display = private.display host;
  };

  apps = nixpkgs.lib.genAttrs (desktops ++ servers) (
    host:
    import ./apps {
      inherit
        wrappers
        merkavah
        hekhal
        replumb
        ublock-origin-lite
        ;
      pkgs = pkgsOf host;
      env = env host;
    }
  );

  # what a deploy checks its base against, and `nixos-version --configuration-revision` tells; a deploy from a dirty tree has none it can use
  revision = {
    system.configurationRevision = self.rev or self.dirtyRev or "unknown";
  };

  # who the machines are to each other
  meshModule = {
    networking.wireguardMesh = private.mesh;
    # what is built from ./example lets in keys that nobody has
    system.preSwitchChecks = nixpkgs.lib.optionalAttrs (private.example or false) {
      example = "echo 'this was built with the values of config/example: build .#ours.nixosConfigurations instead' >&2; exit 1";
    };
  };

  agentsModules = host: nixpkgs.lib.optionals (host == agentsHost) [ ./nixos/agents-host.nix ];
  agentsArguments = {
    inherit
      agentsHost
      merkavah
      kushim
      relayer
      ;
  };

  machine =
    host:
    nixpkgs.lib.nixosSystem {
      specialArgs =
        env host
        // agentsArguments
        // {
          inherit wrappers;
          apps = apps.${host};
          # not the flake's package, which brings nixpkgs again
          llamaCpp = ((pkgsOf host).callPackage "${llama-cpp}/.devops/nix/scope.nix" { }).llama-cpp.override {
            useVulkan = true;
          };
        };
      # inert until a host declares `disko.devices`, `environment.persistence`
      # or `boot.lanzaboote`
      modules = [
        disko.nixosModules.disko
        impermanence.nixosModules.impermanence
        lanzaboote.nixosModules.lanzaboote
        ./nixos/wireguard.nix
        ./nixos/tailnet.nix
        ./nixos/cache.nix
        ./nixos/builds.nix
        ./hosts/${host}
        meshModule
        { nixpkgs.pkgs = pkgsOf host; }
        revision
      ]
      ++ agentsModules host;
    };

  eridu = nixpkgs.lib.nixosSystem {
    specialArgs = agentsArguments // {
      inherit
        private
        fill
        username
        loginKeys
        ;
      theme = themeWith pkgs;
      userKeys = private.userKeys;
    };
    modules = [
      ./nixos/wireguard.nix
      ./nixos/tailnet.nix
      ./nixos/cache.nix
      ./nixos/builds.nix
      ./hosts/eridu
      ./hosts/eridu/impermanence.nix
      ./hosts/eridu/cgit
      ./hosts/eridu/operator-git.nix
      ./hosts/eridu/gitd.nix
      ./nixos/git-acl.nix
      ./nixos/git-ssh.nix
      ./nixos/ledger-copies.nix
      ./nixos/logins.nix
      ./nixos/deploy
      ./nixos/ci
      meshModule
      { nixpkgs.pkgs = pkgs; }
      revision
      disko.nixosModules.default
      impermanence.nixosModules.impermanence
      simple-nixos-mailserver.nixosModules.default
    ]
    ++ agentsModules "eridu"
    ++ nixpkgs.lib.optionals (agentsHost != "eridu") [
      ./hosts/eridu/agents-git.nix
      ./hosts/eridu/public-git.nix
      ./hosts/eridu/feedback.nix
      ./hosts/eridu/pages
      { eridu.deploy.from = agentsHost; }
    ];
  };
  # the Haskell packages of the services
  project =
    import ../nix/project.nix (merkavah.legacyPackages.x86_64-linux.callPackage ({ pkgs }: pkgs) { })
      [
        "eridu-feedback"
        "eridu-merge-runner"
        "eridu-publish"
        "eridu-secrets"
        "eridu-workers"
      ];
in
flake-utils.lib.eachSystem [ "x86_64-linux" ] (system: {
  formatter = pkgs.nixfmt-tree;
  # `nix build .#config.foo` has no host to go on, so it gets the desktop's variant; each desktop's own is `.#config.adze.foo`
  legacyPackages =
    apps.mattock
    // nixpkgs.lib.genAttrs desktops (host: apps.${host})
    // {
      flake-check = pkgs.callPackage ./nixos/flake-check.nix { };
      ur-installer-iso = self.nixosConfigurations.ur-installer.config.system.build.isoImage;
    };
  tests = project.tests.${system};
  checks = project.checks.${system} // {
    # eridu's CI builds this, so mattock and adze substitute it (CACHE.md)
    inherit (apps.mattock) hekhal hk;
    ssh-hybrid = import ./tests/ssh-hybrid.nix { inherit pkgs; };
    logins = import ./tests/logins.nix { inherit pkgs; };
    ssh-jump = import ./tests/ssh-jump.nix {
      inherit pkgs username;
      inherit (apps.adze) openssh;
    };
    deploy = import ./tests/deploy.nix { inherit pkgs; };
    deploy-session = import ./tests/deploy-session.nix { inherit pkgs; };
    git-ssh = import ./tests/git-ssh.nix { inherit pkgs; };
    agents-oom = import ./tests/agents-oom.nix { inherit pkgs; };
    wireguard = import ./tests/wireguard.nix { inherit pkgs; };
    tailnet = import ./tests/tailnet.nix { inherit pkgs; };
    wireguard-new-machine = import ./tests/wireguard-new-machine.nix { inherit pkgs; };
    cache = import ./tests/cache.nix { inherit pkgs; };
    builds = import ./tests/builds.nix { inherit pkgs; };
    build-hook = pkgs.runCommand "build-hook" { } ''
      ${
        pkgs.lib.getExe (
          program "build-hook-test" {
            main = ./tests/build-hook.hs;
            libraries = p: [
              p.aeson
              p.network
            ];
          }
        )
      } ${pkgs.lib.getExe (import ./nixos/build-hook.nix pkgs)}
      touch $out
    '';
    ci = import ./tests/ci.nix { inherit pkgs; };
    build-budget = import ./tests/build-budget.nix { inherit pkgs; };
    backup = import ./tests/backup.nix { inherit pkgs; };
    ledger-copies = import ./tests/ledger-copies.nix { inherit pkgs kushim merkavah; };
    persist = import ./tests/persist.nix { inherit pkgs impermanence; };
    persist-boot = import ./tests/persist-boot.nix { inherit pkgs impermanence; };
    boot-fallback = import ./tests/boot-fallback.nix { inherit pkgs; };
    tpm-unlock = import ./tests/tpm-unlock.nix { inherit pkgs lanzaboote; };
    published-git = import ./tests/published-git.nix { inherit pkgs; };
    feedback = import ./tests/feedback.nix { inherit pkgs kushim merkavah; };
    pages = import ./tests/pages.nix { inherit pkgs; };
    discord-haskell = import ./tests/discord-haskell.nix { inherit pkgs; };
    searxng = import ./tests/searxng.nix { inherit pkgs; };
    reports = import ./tests/reports.nix { inherit pkgs; };
    disk-alarm = import ./tests/disk-alarm.nix { inherit pkgs; };
    refusals-alarm = import ./tests/refusals-alarm.nix { inherit pkgs; };
    relayer = import ./tests/relayer.nix {
      inherit pkgs;
      inherit relayer;
    };
    hekhal-service = import ./tests/hekhal-service.nix {
      inherit pkgs;
      apps = apps.mattock;
    };
  };
  # VMs, which need KVM: CI builds them nightly and on request, and `nix flake check` skips them
  slowChecks = {
    web-browser = import ./tests/web-browser.nix { inherit pkgs merkavah; };
    computer = import ./tests/computer.nix { inherit pkgs merkavah; };
    secrets = import ./tests/secrets.nix { inherit pkgs merkavah; };
  };
})
// {
  nixosConfigurations = nixpkgs.lib.genAttrs (desktops ++ servers) machine // {
    inherit eridu;
    ur-installer = nixpkgs.lib.nixosSystem {
      specialArgs = {
        inherit username private;
        ur = self.nixosConfigurations.ur;
      };
      modules = [
        ./hosts/ur/installer.nix
        { nixpkgs.pkgs = pkgs; }
      ];
    };
  };
}
