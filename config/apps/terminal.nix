# foot and the tools that live in a terminal.
{
  pkgs,
  lib,
  wrappers,
  apps,
  theme,
  ...
}:
let
  # foot closes a window when its shell exits, so a hekhal that cannot start
  # (no socket) would leave no trace of why. Its
  # error is kept for the plain shell that takes the window instead.
  hekhalWindow = pkgs.writeShellScriptBin "hekhal-window" ''
    errors=$(${pkgs.coreutils}/bin/mktemp)
    started=$SECONDS
    ${apps.hekhal}/bin/hekhal 2>"$errors"
    status=$?
    if [ "$status" -ne 0 ] && [ $((SECONDS - started)) -lt 10 ]; then
      # a hekhal that died left the terminal raw, in the kitty keyboard
      # protocol, the alternate screen and mouse reporting: undo all of it
      printf '\e[<u\e[?1049l\e[?1000l\e[?1002l\e[?1003l\e[?1006l\e[?2004l\e[?25h\e[0 q'
      ${pkgs.coreutils}/bin/stty sane
      ${pkgs.coreutils}/bin/cat "$errors"
      echo "hekhal exited with status $status, so this is bash"
      ${pkgs.coreutils}/bin/rm -f "$errors"
      exec ${pkgs.bashInteractive}/bin/bash
    fi
    ${pkgs.coreutils}/bin/rm -f "$errors"
    exit "$status"
  '';
in
{
  # the tools that live in a terminal; anything needing configuration of its
  # own is a wrapper elsewhere
  # foot's shell, named by a path that follows the system, because the foot
  # server keeps the config it started with across switches
  hekhal-window = hekhalWindow;
  inherit (pkgs) binutils;
  inherit (pkgs) cmatrix;
  inherit (pkgs) dig;
  inherit (pkgs) direnv;
  inherit (pkgs) dust;
  inherit (pkgs) file;
  inherit (pkgs) fortune;
  inherit (pkgs) hyfetch;
  inherit (pkgs) inxi;
  inherit (pkgs) jq;
  inherit (pkgs) killall;
  inherit (pkgs) man-pages-posix;
  inherit (pkgs) man-pages;
  inherit (pkgs) nix-direnv;
  inherit (pkgs) nmap;
  inherit (pkgs) python314;
  inherit (pkgs) ripgrep;
  inherit (pkgs) tmux;
  inherit (pkgs) unzip;
  inherit (pkgs) ydotool;
  inherit (pkgs) wl-clipboard;

  less = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.less;
    flagSeparator = "=";
    flags."--search-options" = "W";
  };

  tree = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.tree;
    flags = {
      "-C" = true;
      "-F" = true;
      "--dirsfirst" = true;
    };
    env.LC_COLLATE = "C";
  };

  qalc = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.libqalculate;
    args =
      lib.concatMap
        (o: [
          "-set"
          o
        ])
        [
          "approximation auto"
          "autocalc on"
          "digit grouping on"
          "fractions auto"
          "parsing mode adaptive"
          "unknowns on"
        ];
  };

  btop = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.btop;
    flags = {
      "--config" = "${pkgs.writeTextFile {
        name = "btop.conf";
        text = ''
          update_ms = 1000
          terminal_sync = true

          base_10_sizes = false
          base_10_bitrate = "False"

          vim_keys = true

          shown_boxes = "cpu mem net proc gpu0 gpu1 gpu2 gpu3 gpu4 gpu5"
          proc_sorting = "cpu direct"

          save_config_on_exit = false
          theme_background = false
        '';
      }}";
    };
  };

  # a config file in the store, named by --config, so that nothing is read
  # from $HOME. Windows are made by footclient (nixos/foot.nix runs the
  # server). niri blurs what shows through, so the default background is
  # transparent; cells with a background of their own stay opaque.
  foot = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.foot;
    flagSeparator = "=";
    flags."--config" = pkgs.writeText "foot.ini" ''
      [main]
      shell=/run/current-system/sw/bin/hekhal-window
      term=xterm-256color
      font=${
        lib.replaceStrings [ "-" ] [ "\\-" ] theme.fonts.mono.family
      }:size=${toString theme.fonts.mono.size}, ${lib.head theme.fonts.mono.fallbacks}:size=${toString theme.fonts.mono.size}
      pad=0x0
      font-size-adjustment=1

      [security]
      osc52=enabled

      [scrollback]
      lines=10000
      indicator-position=none

      [cursor]
      style=block
      unfocused-style=hollow
      blink=no
      beam-thickness=1px
      underline-thickness=1px

      [csd]
      preferred=none

      # foot draws box drawing itself (whole cells, no gaps or misalignment),
      # with light lines at half its default thickness
      [tweak]
      box-drawing-base-thickness=0.02

      # the palette is the one place a specific colour, not a role, is the
      # point: a program asking for "red" wants red
      [colors-dark]
      alpha=0
      foreground=${theme.colors.white}
      background=${theme.colors.black}
      regular0=${theme.colors.black}
      regular1=${theme.colors.red}
      regular2=${theme.colors.green}
      regular3=${theme.colors.yellow}
      regular4=${theme.colors.blue}
      regular5=${theme.colors.magenta}
      regular6=${theme.colors.cyan}
      regular7=${theme.colors.white}
      bright0=${theme.colors.grey}
      bright1=${theme.colors.red}
      bright2=${theme.colors.green}
      bright3=${theme.colors.yellow}
      bright4=${theme.colors.blue}
      bright5=${theme.colors.magenta}
      bright6=${theme.colors.cyan}
      bright7=${theme.colors.white}

      # alacritty's bindings and nothing else
      [key-bindings]
      font-increase=Control+plus Control+equal Control+KP_Add
      search-start=none
      spawn-terminal=none
      show-urls-launch=none
      prompt-prev=none
      prompt-next=none
      unicode-input=none
      scrollback-home=Shift+Home
      scrollback-end=Shift+End

      [mouse-bindings]
      select-extend=none
      select-extend-character-wise=none
    '';
  };
}
