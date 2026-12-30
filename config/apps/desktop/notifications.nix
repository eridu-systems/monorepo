# mako, the notification daemon, in the theme's colours.
{
  pkgs,
  wrappers,
  theme,
  color,
  ...
}:
let
  c = color.hashAll theme.roles;
in
{
  # Started by D-Bus activation on the first notification, through the unit
  # mako ships; both name the binary, so they are patched to name this
  # wrapper instead of the unconfigured one.
  mako = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.mako;
    filesToPatch = [
      "share/dbus-1/services/*.service"
      "share/systemd/user/*.service"
    ];
    flags."--config" = pkgs.writeText "mako.ini" ''
      font=${theme.fonts.mono.family} ${toString theme.fonts.mono.size}
      text-color=${c.foreground}
      # fully transparent; the blur comes from niri's layer-rule
      background-color=${c.surface}00
      border-size=0
      margin=0
      padding=8,12
      width=420
      icons=0
      max-visible=5
      default-timeout=10000
      layer=overlay
      anchor=top-right
      format=<b>%s</b>\n%b

      [urgency=low]
      text-color=${c.dim}

      [urgency=critical]
      default-timeout=0
      format=<b><span foreground="${c.accent}">%s</span></b>\n%b
    '';
  };
}
