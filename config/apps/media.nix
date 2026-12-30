# Programs for pictures, sound and video.
{
  pkgs,
  lib,
  private,
  wrappers,
  apps,
  theme,
  homeDir,
  ...
}:
{
  inherit (pkgs) alsa-utils;
  inherit (pkgs) ffmpeg;
  inherit (pkgs) furnace;
  inherit (pkgs) gimp;
  inherit (pkgs) krita;
  inherit (pkgs) playerctl;
  inherit (pkgs) yt-dlp;

  imv = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.imv;
    flags."-b" = "checks";
    env = {
      "imv_config" = "${pkgs.writeTextFile {
        name = "imv.conf";
        text = ''
          [options]
          scaling_mode = shrink
          overlay_font = ${theme.fonts.mono.family}:24

          [binds]
          h = prev
          j = zoom -2
          k = zoom 2
          l = next

          <Shift+H> = pan 32 0
          <Shift+J> = pan 0 -32
          <Shift+K> = pan 0 32
          <Shift+L> = pan -32 0
          o = overlay
        '';
      }}";
    };
  };

  alarm = pkgs.writeShellScriptBin "alarm" ''
    sleep $1 | ${pkgs.pv}/bin/pv -t; ${apps.mpv}/bin/mpv ${private.assets}/alarm.wav --loop
  '';

  mpv = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.mpv;
    flagSeparator = "=";
    flags = {
      "--script" = "${pkgs.mpvScripts.mpris}/share/mpv/scripts/mpris.so";
      "--input-conf" = "${pkgs.writeTextFile {
        name = "mpv-input.conf";
        text = ''
          MBTN_LEFT cycle pause

          WHEEL_DOWN add volume -5
          WHEEL_UP add volume 5

          h seek -5
          j add volume -5
          k add volume  5
          l seek  5

          LEFT seek -5
          DOWN add volume -5
          UP add volume  5
          RIGHT seek  5

          Alt+h add video-pan-x  0.1         # move the video right
          Alt+j add video-pan-y -0.1         # move the video up
          Alt+k add video-pan-y  0.1         # move the video down
          Alt+l add video-pan-x -0.1         # move the video left
          =     add video-zoom   0.1         # zoom in
          -     add video-zoom  -0.1         # zoom out

          # blunts harsh stereo mixes without going full mono
          Shift+m af toggle "lavfi=[pan=stereo|c0=0.6*c0+0.4*c1|c1=0.4*c0+0.6*c1]"
          Alt+L cycle-values loop-playlist inf no
        '';
      }}";
      "--include" = "${pkgs.writeTextFile {
        name = "mpv.conf";
        text = ''
          audio-display=%2%no
          audio-pitch-correction=%2%no
          gapless-audio=yes
          prefetch-playlist=yes

          # a file by itself ends
          [playlist]
          profile-cond=get("playlist-count", 0) > 1
          profile-restore=copy
          loop-playlist=inf
        '';
      }}";
    };
  };

  beets = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.beets;
    flags = {
      "-c" = "${pkgs.writeTextFile {
        name = "beets.yaml";
        text = ''
          plugins:
            - musicbrainz
            - missing
            - fetchart
            - inline
            - ftintitle
            - advancedrewrite
            - convert
          directory: ${homeDir}/GIT/music
          library: ${homeDir}/GIT/music/beets.db
          convert:
            format: opus
            formats:
              opus:
                command: ffmpeg -i $source -c:a libopus -b:a 160k $dest
                extension: opus

          import:
            move: true
          match:
            preferred:
              countries:
                - XW
              media:
                - Digital Media|File

          item_fields:
            padded_track: |
              total = tracktotal if tracktotal else 1
              return str(track).zfill(len(str(total)))
          format_album: $albumartist:$album%aunique{}
          format_item: $artist:$album%aunique{}:$title
          paths:
            comp: Various Artists/$album%aunique{}/''${padded_track} $title
            default: $albumartist/$album%aunique{}/''${padded_track} $title
            singleton: $artist/$title%sunique{}
          replace:
            '[\\/]': _
            '[\x00-\x1f]': _
            \s+$: ""
            ^\s+: ""
            ‘: "'"
            ’: "'"
            “: '"'
            ”: '"'
          advancedrewrite: ${
            builtins.toJSON (lib.mapAttrsToList (from: to: { "artist ${from}" = to; }) private.artists)
          }
        '';
      }}";
    };
  };
}
