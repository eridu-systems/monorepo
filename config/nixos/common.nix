# What the desktops have beyond base.nix: the niri session, keyboard, fonts, theming and programs.
{
  theme,
  display,
  username,
  userDirs,
  userKeyPath,
  syncdir,
  config,
  lib,
  pkgs,
  apps,
  private,
  ...
}:
let
  # The systemd branch of niri-session with the variables named: its own
  # `systemctl --user import-environment` names none, which systemd now warns
  # of on tty1 at every login.
  niriSession = pkgs.writeShellScript "niri-session" ''
    systemctl=${config.systemd.package}/bin/systemctl
    if $systemctl --user -q is-active niri.service; then
      echo 'A niri session is already running.'
      exit 1
    fi
    $systemctl --user reset-failed
    $systemctl --user import-environment $(compgen -e)
    ${pkgs.dbus}/bin/dbus-update-activation-environment --all
    $systemctl --user --wait start niri.service
    $systemctl --user start --job-mode=replace-irreversibly niri-shutdown.target
    $systemctl --user unset-environment WAYLAND_DISPLAY DISPLAY XDG_SESSION_TYPE XDG_CURRENT_DESKTOP NIRI_SOCKET
  '';
in
{
  imports = [
    ./base.nix
    ./dictation.nix
    ./foot.nix
    ./hekhal.nix
    private.desktop
  ];

  services.upower.enable = true;

  services.keyd = {
    enable = true;
    keyboards.default = {
      ids = [ "*" ];
      settings.main = {
        capslock = "layer(meta)";
      };
      settings.shift = {
        f1 = "f13";
        f2 = "f14";
        f3 = "f15";
        f4 = "f16";
        f5 = "f17";
        f6 = "f18";
        f7 = "f19";
        f8 = "f20";
        f9 = "f21";
        f10 = "f22";
        f11 = "f23";
        f12 = "f24";
      };
      # extra binds for 60% keyboard
      settings.control.esc = "grave";
      settings.alt.delete = "insert";
      settings.alt.pageup = "home";
      settings.alt.pagedown = "end";
      # preserve muscle memory when using laptop
      settings.control.grave = "grave";
    };
  };

  # nixpkgs' /etc/issue wraps the greeting and help lines in blank lines, so
  # emptying those two still leaves the login prompt several rows down the
  # screen. Replace the whole file instead to start it in the corner.
  environment.etc.issue = lib.mkForce { text = ""; };

  hardware.graphics.enable = true;

  # Toolkit apps get the dark variant of their default theme. There are three
  # places to say so and no way to derive one from another: GTK3 reads
  # settings.ini out of XDG_CONFIG_DIRS, libadwaita and anything GNOME-ish
  # reads the color-scheme gsetting, and Qt reads the platform theme's style.
  # Cursor blinking is the same story, except that on Wayland GTK reads it
  # from the gsetting too, and settings.ini only reaches GTK under XWayland.
  environment.etc."xdg/gtk-3.0/settings.ini".text = ''
    [Settings]
    gtk-application-prefer-dark-theme=1
    gtk-cursor-blink=false
  '';
  environment.etc."xdg/gtk-4.0/settings.ini".text = ''
    [Settings]
    gtk-application-prefer-dark-theme=1
    gtk-cursor-blink=false
  '';

  # There is no display manager, so nothing runs xdg-user-dirs-update and GLib's
  # g_get_user_special_dir() has no user-dirs.dirs to read — it returns NULL,
  # and apps fall back to $HOME/<Capitalised> and recreate those (Firefox does
  # this to ~/Downloads on every start). Render the file from userDirs
  # (flake.nix), which the firefox download pref also names. L+ so it survives
  # adze wiping $HOME. The download dir is created too, since qutebrowser
  # complains on startup when it is missing.
  #
  # ~/.XCompose is the one custom-compose-sequences path every toolkit agrees
  # on: GTK's GtkIMContextSimple falls back to it when ~/.config/gtk-3.0 (or
  # -4.0)/Compose is absent, and it's also libX11's and libxkbcommon's own
  # default when XCOMPOSEFILE (set for the terminal's children in terminal.nix)
  # isn't in the environment — so one symlink covers GTK apps, Firefox
  # included, without needing XCOMPOSEFILE at all.
  #
  # These are for this user alone, as the agents' user can't write in this home.
  systemd.user.tmpfiles.users.${username}.rules =
    let
      file = pkgs.writeText "user-dirs.dirs" (
        lib.concatLines (
          lib.mapAttrsToList (name: path: ''XDG_${lib.toUpper name}_DIR="${path}"'') userDirs
        )
      );
    in
    [
      "L+ %h/.config/user-dirs.dirs - - - - ${file}"
      "d ${userDirs.download} - - - -"
      "L+ %h/.XCompose - - - - ${../apps/assets/XCompose}"
    ];

  programs.dconf = {
    enable = true;
    profiles.user.databases = [
      {
        settings."org/gnome/desktop/interface" = {
          color-scheme = "prefer-dark";
          cursor-blink = false;
          gtk-enable-primary-paste = false;
        };
      }
    ];
  };

  qt = {
    enable = true;
    # qgnomeplatform, which follows the same color-scheme gsetting as above
    platformTheme = "gnome";
    style = "adwaita-dark";
  };
  # The qt module sets these in environment.variables, which only shells that
  # source /etc/set-environment see, so without pam_env a Qt app started
  # any other way wouldn't get them. They are the options verbatim, as there.
  environment.sessionVariables = {
    QT_QPA_PLATFORMTHEME = config.qt.platformTheme;
    QT_STYLE_OVERRIDE = config.qt.style;
  };

  # Reach everything under niri through the login shell's
  # /etc/set-environment.
  environment.variables = {
    EDITOR = "nvim";
    SDL_VIDEODRIVER = "wayland";
    # passphrase prompts stay on the terminal asking for them
    SSH_ASKPASS_REQUIRE = "never";
  };

  # The login prompt comes below systemd's [  OK  ] lines instead of wiping them.
  # This is for every tty: a drop-in for getty@tty1 alone has the same file name
  # as NixOS' for getty@, overrides.conf, and so hides it and its ExecStart, and
  # tty1 then has no login at all.
  systemd.services."getty@".serviceConfig.TTYVTDisallocate = false;

  # tty1 is the desktop session, and this is its first shell. It is told
  # apart by its controlling terminal, which nothing else of ours runs on:
  # everything under niri gets a pty.
  programs.bash.loginShellInit = ''
    if [[ $- == *i* && $(tty) == /dev/tty1 ]]; then
      # unlock first, so niri and everything started under it can sign and
      # push unattended, then hand the tty to the compositor. every other
      # tty stays a plain shell.
      unlock-keys || true
      # niriSession runs niri as niri.service; see xdg.portal below.
      [[ -v WAYLAND_DISPLAY ]] || exec ${niriSession}
    fi
  '';

  # what the desktop keeps of the operator's and the system's, besides persist.nix's
  environment.persistence."/persist" = {
    directories = [
      "/var/lib/bluetooth"
      "/var/lib/cups"
      "/var/lib/upower"
    ];
    # non-hidden persisted directories should be all caps, to distinguish from
    # XDG's user dirs
    users.${username}.directories = [
      (baseNameOf syncdir)
      "GIT"
      # anything else that should be kept between boots but not necessarily
      # synced
      "MISCELLANEOUS"
      # the settings/config and instructions files are declarative
      # (apps/agents.nix), but the login credentials, history and per-project
      # trust that claude-code writes alongside them are not
      ".claude"
      # the profile: cookies, logins, local storage. Firefox's own config is
      # declarative (browser.nix), so only the mutable per-profile state is
      # kept, plus its disk cache to avoid refetching on every boot.
      ".mozilla/firefox"
      ".cache/mozilla/firefox"
      # likewise: cookies, history, local storage; the config is declarative
      ".local/share/qutebrowser"
      ".cache/qutebrowser"
      # bookmarks, quickmarks, and per-site permission answers in autoconfig.yml
      ".config/qutebrowser"
      ".local/state/hekhal" # history, and the built rc.hs
      ".local/state/nvim" # swapfiles and logs
      ".local/state/wireplumber" # per-device volumes
      ".local/share/direnv" # the allowlist of approved .envrc files
      ".cache/nix-direnv" # cached dev shells; rebuilt on demand otherwise
      ".local/share/qalculate" # qalc history and saved definitions
      # annoying message about it being recreated on every run otherwise; not
      # enough to bother with declarative config
      ".config/cabal"
      # long startup times for these without caching
      ".local/share/krita"
      ".cache/krita"
      ".config/GIMP/3.2" # gimp seems to store everything in .config
      ".local/share/facetious" # who the operator is to our own services, and whom they know
    ];
  };

  services.pipewire = {
    enable = true;
    pulse.enable = true;
    alsa.enable = true;
  };

  # Screencasting goes through xdg-desktop-portal-gnome, which asks niri for
  # the stream over D-Bus. The portal units are Requisite= on
  # graphical-session.target, which only niri.service brings up, so the
  # session runs as that unit (bash starts it with niriSession) rather than
  # as a bare `niri --session`. This is the part of nixpkgs' programs.niri
  # that matters here, without the nautilus, gnome-keyring and speechd it
  # also brings.
  xdg.portal = {
    enable = true;
    extraPortals = [
      pkgs.xdg-desktop-portal-gnome
      pkgs.xdg-desktop-portal-gtk
    ];
    # niri's own niri-portals.conf, minus the Secret portal and with the
    # FileChooser on gtk, since the gnome one needs nautilus
    config.niri = {
      default = [
        "gnome"
        "gtk"
      ];
      "org.freedesktop.impl.portal.Access" = "gtk";
      "org.freedesktop.impl.portal.FileChooser" = "gtk";
      "org.freedesktop.impl.portal.Notification" = "gtk";
    };
  };
  systemd.packages = [ apps.niri ];
  environment.etc."niri/config.kdl".source = "${apps.niri-config}/config.kdl";
  # hands the backlight to the video group; brightnessctl writes sysfs directly
  services.udev.packages = [ apps.brightnessctl ];
  systemd.user.services.niri = {
    # the packaged unit names the unwrapped niri, which has no config
    serviceConfig.ExecStart = [
      ""
      "${apps.niri}/bin/niri --session"
    ];
    # restarting it would end the session
    restartIfChanged = false;
    # niriSession imports the login PATH into the user manager, which is
    # what spawned programs find niri and friends on; the NixOS default
    # PATH in the drop-in would override it
    enableDefaultPath = false;
  };
  # the user bus reads its service files only when it starts or reloads, and
  # switch-to-configuration reloads no user units, so a D-Bus service new to
  # the user profile would not be activatable until the next login
  system.userActivationScripts.reloadUserBus = ''
    if ${config.systemd.package}/bin/systemctl --user is-active --quiet dbus.service; then
      ${config.systemd.package}/bin/systemctl --user reload dbus.service
    fi
  '';

  services.printing.enable = true;

  programs.ssh.startAgent = true;
  programs.nix-ld.enable = true;

  # one sudo login covers every terminal of the user for the timeout, since
  # each statement in hekhal runs on a pty of its own
  security.sudo.extraConfig = ''
    Defaults:${username} timestamp_type=global
  '';

  users.users.${username} = {
    extraGroups = [ "video" ];
    packages = lib.attrValues apps;
  };

  # the private half never leaves the machine; ~/.ssh is persisted by
  # persist.nix, so this runs once per install
  systemd.services.user-ssh-key = {
    description = "${username}'s ssh key, if missing";
    wantedBy = [ "multi-user.target" ];
    unitConfig.ConditionPathExists = "!${userKeyPath}";
    serviceConfig = {
      Type = "oneshot";
      User = username;
      ExecStart = "${pkgs.openssh}/bin/ssh-keygen -q -t mldsa44-ed25519 -N \"\" -C ${username}@${config.networking.hostName} -f ${userKeyPath}";
    };
  };

  # swaylock-plugin calls pam_start with its own binary name
  security.pam.services.swaylock-plugin = {
    text = ''
      auth include login
    '';
  };

  environment.systemPackages = [ pkgs.neovim ];

  fonts.packages = map (font: font.package) (lib.attrValues theme.fonts) ++ theme.extraFontPackages;
  fonts.fontDir.enable = true;
  # Qt turns hinting off whenever the output is scaled, so everything else
  # follows suit; otherwise the same font at the same size has a taller
  # x-height in some programs than in others.
  fonts.fontconfig.hinting.enable = display.scaling == 1.0;
  # Remap font families we do not ship onto the ones we do, and give the
  # theme's own faces an explicit fallback order for characters they lack —
  # otherwise fontconfig picks whatever sorts first and lands on an unrelated
  # family. Both tables live in lib/theme.nix. Shipped as conf.d drop-ins
  # rather than via `fonts.fontconfig.localConf`, because that option writes
  # /etc/fonts/local.conf, which fontconfig 2.17 never reads: the relative
  # include in conf.d/51-local.conf does not resolve to it.
  fonts.fontconfig.confPackages =
    let
      aliasRule = from: to: ''
        <match target="pattern">
          <test name="family"><string>${from}</string></test>
          <edit name="family" mode="assign" binding="same"><string>${to}</string></edit>
        </match>
      '';
      # `append` inserts just after the family that matched, so one edit holding
      # the whole list is what keeps the order; separate edits would each land
      # against the same match and come out reversed.
      fallbackRule = from: tos: ''
        <match target="pattern">
          <test name="family"><string>${from}</string></test>
          <edit name="family" mode="append" binding="same">
            ${lib.concatMapStringsSep "\n    " (to: "<string>${to}</string>") tos}
          </edit>
        </match>
      '';
    in
    [
      (pkgs.writeTextDir "etc/fonts/conf.d/60-family-aliases.conf" ''
        <?xml version="1.0"?>
        <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
        <fontconfig>
        ${lib.concatStrings (lib.mapAttrsToList aliasRule theme.familyAliases)}
        <!-- Arial Black is its own family, not Arial at weight black. -->
        <match target="pattern">
          <test name="family"><string>Arial Black</string></test>
          <edit name="family" mode="assign" binding="same"><string>${theme.fonts.sansSerif.family}</string></edit>
          <edit name="weight" mode="assign"><const>black</const></edit>
        </match>
        </fontconfig>
      '')
      (pkgs.writeTextDir "etc/fonts/conf.d/65-family-fallbacks.conf" ''
        <?xml version="1.0"?>
        <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
        <fontconfig>
        ${lib.concatStrings (lib.mapAttrsToList fallbackRule theme.familyFallbacks)}
        </fontconfig>
      '')
    ];
  fonts.fontconfig.defaultFonts = {
    serif = [ theme.fonts.serif.family ];
    sansSerif = [ theme.fonts.sansSerif.family ];
    monospace = [ theme.fonts.mono.family ];
  };
}
