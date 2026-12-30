# niri, the compositor, with its config, and niri-headless to check visual changes off screen.
{
  pkgs,
  lib,
  wrappers,
  apps,
  theme,
  color,
  display,
  private,
  username,
  ...
}:
let
  c = color.hashAll theme.roles;
  desk = private.desk pkgs;

  outputs = lib.concatStringsSep "\n" (
    lib.mapAttrsToList (name: output: ''
      output "${name}" {
          scale ${toString display.scaling}
          mode "${toString output.width}x${toString output.height}@${toString output.fps}"
          position ${output.position}
      }
    '') display.outputs
  );

  # everything but where the session runs and what it starts, so that the
  # session and niri-headless share it. The foot binds pass --client-environment
  # so that a window's shell has niri's environment, not the foot server's.
  settings = pkgs.writeText "niri-settings.kdl" ''
    input {
        warp-mouse-to-focus
        disable-power-key-handling
        focus-follows-mouse max-scroll-amount="50%"
        
        keyboard {
            xkb {
                options "compose:ralt"
            }
        }

        touchpad {
            tap
            accel-speed 1.0
            accel-profile "flat"
        }

        mouse {
            accel-speed 1.0
            accel-profile "flat"
            scroll-factor 2.0
        }
        
        trackpoint {
            accel-speed 0.5
            accel-profile "flat"
        }
    }

    layout {
        gaps 0
        background-color "transparent"

        center-focused-column "never"

        preset-column-widths {
            proportion 0.372
            proportion 0.5
            proportion 0.628
            proportion 1.0
        }

        preset-window-heights {
            proportion 1.0
        }

        default-column-width { proportion 0.372; }

        focus-ring { off; }
    }

    blur {
        passes 3
        offset 2
        saturation 1.0
    }

    layer-rule {
        match namespace="^shaderbg$"
        place-within-backdrop true
    }

    // applies to the bar and to notifications
    layer-rule {
        match namespace="^i3bar-river$"
        match namespace="^notifications$"
        background-effect {
            blur true
        }
        shadow {
            on
            softness 0
            spread 0
            offset x=0 y=0
            draw-behind-window true
            color "#ffffff10"
        }
    }

    window-rule {
        match app-id="^foot(client)?$"
        match app-id="^org.qutebrowser.qutebrowser$"

        background-effect {
            blur true
        }
    }
    window-rule {
        clip-to-geometry true
    }
    window-rule {
        open-maximized true
        match is-focused=true
        shadow {
            on
            softness 0
            spread 0
            offset x=0 y=0
            draw-behind-window true
            color "#ffffff10"
        }
    }

    overview {
      backdrop-color "${c.background}"
      workspace-shadow {
        off
      }
    }

    gestures {
        hot-corners {
            off
        }
    }

    hotkey-overlay {
        skip-at-startup
    }

    prefer-no-csd

    screenshot-path "~/screenshots/%Y-%m-%dT%H:%M:%S %Z.png"

    animations {
        window-resize {
            off
        }
    }

    cursor {
        xcursor-theme "breeze_cursors"
        xcursor-size 32
        hide-when-typing
    }

    recent-windows {
        off
    }

    clipboard {
        disable-primary
    }

    binds {
        // navigation

        Mod+H     { focus-column-left; }
        Mod+J     { focus-window-or-workspace-down; }
        Mod+K     { focus-window-or-workspace-up; }
        Mod+L     { focus-column-right; }

        Mod+Shift+H     { move-column-left; }
        Mod+Shift+J     { move-window-down-or-to-workspace-down; }
        Mod+Shift+K     { move-window-up-or-to-workspace-up; }
        Mod+Shift+L     { move-column-right; }

        Mod+Ctrl+H      { focus-monitor-left; }
        Mod+Ctrl+J      { focus-monitor-down; }
        Mod+Ctrl+K      { focus-monitor-up; }
        Mod+Ctrl+L      { focus-monitor-right; }

        Mod+Shift+Ctrl+H     { move-column-to-monitor-left; }
        Mod+Shift+Ctrl+J     { move-column-to-monitor-down; }
        Mod+Shift+Ctrl+K     { move-column-to-monitor-up; }
        Mod+Shift+Ctrl+L     { move-column-to-monitor-right; }

        Mod+1 { focus-workspace 1; }
        Mod+2 { focus-workspace 2; }
        Mod+3 { focus-workspace 3; }
        Mod+4 { focus-workspace 4; }
        Mod+5 { focus-workspace 5; }
        Mod+6 { focus-workspace 6; }
        Mod+7 { focus-workspace 7; }
        Mod+8 { focus-workspace 8; }
        Mod+9 { focus-workspace 9; }
        Mod+Shift+1 { move-column-to-workspace 1; }
        Mod+Shift+2 { move-column-to-workspace 2; }
        Mod+Shift+3 { move-column-to-workspace 3; }
        Mod+Shift+4 { move-column-to-workspace 4; }
        Mod+Shift+5 { move-column-to-workspace 5; }
        Mod+Shift+6 { move-column-to-workspace 6; }
        Mod+Shift+7 { move-column-to-workspace 7; }
        Mod+Shift+8 { move-column-to-workspace 8; }
        Mod+Shift+9 { move-column-to-workspace 9; }

        Mod+WheelScrollDown  cooldown-ms=150 { focus-workspace-down; }
        Mod+WheelScrollUp    cooldown-ms=150 { focus-workspace-up; }
        Mod+WheelScrollRight                 { focus-column-right; }
        Mod+WheelScrollLeft                  { focus-column-left; }

        Mod+TouchpadScrollDown  { focus-workspace-down; }
        Mod+TouchpadScrollUp    { focus-workspace-up;  }
        Mod+TouchpadScrollLeft  { focus-column-left; }
        Mod+TouchpadScrollRight { focus-column-right; }

        // layout

        Mod+Tab repeat=false { toggle-overview; }

        Mod+BracketLeft      { consume-or-expel-window-left; }
        Mod+BracketRight     { consume-or-expel-window-right; }
        Mod+Comma            { consume-window-into-column; }
        Mod+Period           { expel-window-from-column; }

        Mod+R                { switch-preset-column-width; }
        Mod+Shift+R          { switch-preset-window-height; }

        Mod+F                { maximize-column; }
        Mod+Shift+F          { fullscreen-window; }
        Mod+Ctrl+F           { expand-column-to-available-width; }

        Mod+Minus            { set-column-width "-10%"; }
        Mod+Equal            { set-column-width "+10%"; }
        Mod+Shift+Minus      { set-window-height "-10%"; }
        Mod+Shift+Equal      { set-window-height "+10%"; }

        Mod+V { toggle-window-floating; }
        Mod+W { toggle-column-tabbed-display; }

        Mod+Escape allow-inhibiting=false { toggle-keyboard-shortcuts-inhibit; }

        // other

        Mod+Return       repeat=false { spawn "${apps.foot}/bin/footclient" "--client-environment"; }
        Mod+B      repeat=false { spawn "/etc/profiles/per-user/${username}/bin/qutebrowser"; }
        Mod+Shift+D      repeat=false { spawn "${apps.discord}/bin/discord"; }
        Mod+S      repeat=false { spawn "/run/current-system/sw/bin/voxtype" "record" "toggle"; }
        Mod+C      repeat=false { close-window; }

        Mod+Q       { quit; } 
        Mod+D repeat=false { spawn "${lockScreen}"; }
        Mod+P repeat=false { power-off-monitors; }

        Mod+Shift+S { screenshot; }

        Mod+N       repeat=false { spawn "${apps.mako}/bin/makoctl" "dismiss"; }
        Mod+Shift+N repeat=false { spawn "${apps.mako}/bin/makoctl" "dismiss" "--all"; }

        // media control

        XF86AudioRaiseVolume  allow-when-locked=true { spawn-sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.02+ -l 1.0"; }
        XF86AudioLowerVolume  allow-when-locked=true { spawn-sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.02-"; }
        XF86AudioMute         allow-when-locked=true { spawn-sh "wpctl set-mute   @DEFAULT_AUDIO_SINK@ toggle"; }
        XF86AudioMicMute      allow-when-locked=true { spawn-sh "wpctl set-mute   @DEFAULT_AUDIO_SOURCE@ toggle"; }
        Mod+Up                allow-when-locked=true { spawn-sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.02+ -l 1.0"; }
        Mod+Down              allow-when-locked=true { spawn-sh "wpctl set-volume @DEFAULT_AUDIO_SINK@ 0.02-"; }

        XF86AudioPlay         allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv play-pause"; }
        XF86AudioStop         allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv stop"; }
        XF86AudioPrev         allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv previous"; }
        XF86AudioNext         allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv next"; }
        Mod+Space             allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv play-pause"; }
        Mod+Left              allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv previous"; }
        Mod+Right             allow-when-locked=true { spawn-sh "${apps.playerctl}/bin/playerctl -p mpv next"; }

        XF86MonBrightnessUp   allow-when-locked=true { spawn "${apps.brightnessctl}/bin/brightnessctl" "--class=backlight" "set" "+10%"; }
        XF86MonBrightnessDown allow-when-locked=true { spawn "${apps.brightnessctl}/bin/brightnessctl" "--class=backlight" "set" "10%-"; }
        Mod+Apostrophe        allow-when-locked=true { spawn "${apps.brightnessctl}/bin/brightnessctl" "--class=backlight" "set" "+10%"; }
        Mod+Semicolon         allow-when-locked=true { spawn "${apps.brightnessctl}/bin/brightnessctl" "--class=backlight" "set" "10%-"; }
    }
  '';

  # niri keeps the screen locked when the locker dies, and only another locker
  # can unlock it then
  lockScreen = pkgs.writeShellScript "lock-screen" ''
    niri msg action power-off-monitors
    until ${apps.swaylock-plugin}/bin/swaylock-plugin || ! niri msg version; do
      sleep 1
    done
  '';

  spawn = lib.concatMapStrings (cmd: ''
    spawn-at-startup "${cmd}"
  '');

  # what draws the desktop, as opposed to services that must only run once
  desktop = spawn [
    "${apps.shaderbg-wallpaper}/bin/shaderbg-wallpaper"
    "${apps.i3bar-river}/bin/i3bar-river"
  ];

  headlessOutput = lib.head (lib.attrValues display.outputs);

  # records how to reach the headless niri, which only its children are told
  headlessReady = pkgs.writeShellScript "niri-headless-ready" ''
    for v in WAYLAND_DISPLAY NIRI_SOCKET DISPLAY; do
      if [[ -v $v ]]; then declare -p "$v"; fi
    done > "$NIRI_HEADLESS_DIR/env.tmp"
    mv "$NIRI_HEADLESS_DIR/env.tmp" "$NIRI_HEADLESS_DIR/env"
  '';

  headlessConfig = pkgs.writeText "niri-headless.kdl" ''
    include "${settings}"

    output "winit" {
        scale ${toString display.scaling}
    }

    ${desktop}
    spawn-at-startup "${headlessReady}"

    // with no input devices the pointer would sit mid-screen in every capture
    cursor {
        hide-after-inactive-ms 0
    }
  '';

  # sway is only there to host niri's winit backend: niri's own headless
  # backend cannot be chosen at runtime and has no dmabuf for clients
  headlessHost = pkgs.writeText "niri-headless-sway.conf" ''
    output HEADLESS-1 resolution ${toString headlessOutput.width}x${toString headlessOutput.height}
    default_border none
    exec ${pkgs.writeShellScript "niri-headless-session" ''
      printf '%s' "$WAYLAND_DISPLAY" > "$NIRI_HEADLESS_DIR/host"
      exec ${apps.niri}/bin/niri -c ${headlessConfig}
    ''}
  '';
in
{
  inherit (pkgs) brightnessctl;
  inherit (pkgs) xwayland-satellite;
  inherit (pkgs) xwayland;
  inherit (pkgs) wev;
  inherit (pkgs) keyd; # for monitoring events

  niri-config = pkgs.writeTextDir "config.kdl" ''
    include "${settings}"

    ${outputs}

    ${desktop}
    ${spawn desk.started}
  '';

  niri = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.niri;
    env = {
      # a path that follows the system (nixos/common.nix), which niri loads
      # again when a switch changes it
      "NIRI_CONFIG" = "/etc/niri/config.kdl";
      "XCURSOR_PATH" = "${pkgs.kdePackages.breeze}/share/icons/";
    };
  };

  niri-headless = pkgs.writeShellApplication {
    name = "niri-headless";
    runtimeInputs = [
      pkgs.sway
      pkgs.grim
      pkgs.wf-recorder
      pkgs.wtype
      pkgs.util-linux
      pkgs.dbus
      apps.niri
    ];
    text = ''
      usage() {
        cat <<'EOF'
      usage: niri-headless SCRIPT

      Runs SCRIPT with bash -e inside a copy of the niri session that draws
      into a headless compositor rather than onto the screen. It has the
      session's settings, wallpaper and bar, but none of its services, at the
      size and scale of this host's first output (${toString headlessOutput.width}x${toString headlessOutput.height} at ${toString display.scaling}).

      In SCRIPT, WAYLAND_DISPLAY, NIRI_SOCKET and DISPLAY name the copy, so
      programs open there and `niri msg` drives it; `wtype` types into it.
      `screenshot [GRIM-OPTIONS] FILE` captures it as grim would, in physical
      pixels, and `record SECONDS FILE.mp4` films it. Clients take a moment to
      draw, so sleep before capturing. Everything is torn down when SCRIPT
      exits.

      The runtime directory and the session bus are the copy's too: no
      program finds one that runs in the real session, nor its sound. Open a
      terminal with `foot`, as `footclient` has no server.

      It needs a GPU, so it runs on mattock and adze, not on ur or eridu.
      EOF
      }
      if [ "''${1-}" = --help ]; then usage; exit; fi
      if [ $# -ne 1 ]; then usage >&2; exit 2; fi

      # nothing here may reach the real session
      unset WAYLAND_DISPLAY DISPLAY NIRI_SOCKET SWAYSOCK

      NIRI_HEADLESS_DIR=$(mktemp -d)
      export NIRI_HEADLESS_DIR
      export XDG_RUNTIME_DIR=$NIRI_HEADLESS_DIR
      export DBUS_SESSION_BUS_ADDRESS=unix:path=$NIRI_HEADLESS_DIR/bus

      # The session and SCRIPT each run in a PID namespace, so that ending one
      # takes everything in it: niri outlives the loss of its winit host, and
      # what clients start need not be wayland clients that go with it. A
      # namespace ends with its first process, which ends with the unshare
      # that started it, which ends with this script, however it ends. SCRIPT's
      # goes first, because a client whose compositor goes before it prints the
      # lost connection to SCRIPT's stderr. An array rather than a function,
      # since a function run in the background runs in a subshell, which would
      # be what setpriv's parent is.
      isolated=(setpriv --pdeathsig KILL unshare --user --map-current-user --pid --fork --kill-child --)

      "''${isolated[@]}" dbus-daemon --config-file=${pkgs.dbus}/share/dbus-1/session.conf \
        --nofork --address="$DBUS_SESSION_BUS_ADDRESS" >"$NIRI_HEADLESS_DIR/bus.log" 2>&1 &
      bus=$!
      while ! [ -e "$NIRI_HEADLESS_DIR/bus" ] && kill -0 "$bus" 2>/dev/null; do sleep 0.05; done

      WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 \
        "''${isolated[@]}" sway -c ${headlessHost} >"$NIRI_HEADLESS_DIR/log" 2>&1 &
      session=$!
      trap 'kill "$session" "$bus" 2>/dev/null; rm -rf "$NIRI_HEADLESS_DIR"' EXIT

      for _ in $(seq 100); do
        if [ -e "$NIRI_HEADLESS_DIR/env" ]; then break; fi
        sleep 0.1
      done
      if ! [ -e "$NIRI_HEADLESS_DIR/env" ]; then
        echo "niri-headless: the session did not start" >&2
        cat "$NIRI_HEADLESS_DIR/log" >&2
        exit 1
      fi

      HOST_DISPLAY=$(<"$NIRI_HEADLESS_DIR/host")
      export HOST_DISPLAY
      screenshot() { WAYLAND_DISPLAY=$HOST_DISPLAY grim "$@"; }
      record() {
        WAYLAND_DISPLAY=$HOST_DISPLAY timeout --signal=INT "$1" wf-recorder --overwrite --file "$2" >"$NIRI_HEADLESS_DIR/record" 2>&1 \
          || [ $? -eq 124 ] || { cat "$NIRI_HEADLESS_DIR/record" >&2; return 1; }
      }
      # an application takes no key before it has the new keyboard's keymap
      wtype() { command wtype -s 300 "$@"; }
      export -f screenshot record wtype

      # shellcheck disable=SC1091
      source "$NIRI_HEADLESS_DIR/env"
      "''${isolated[@]}" bash -e -c "$1"
    '';
  };
}
// desk.programs
