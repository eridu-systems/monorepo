# What a shell sets for a program with a window of hekhal's, given where its fonts are, and a configuration of fontconfig, for the title bar.
{
  fonts,
  fontconfig,
}:
''
  export HEKHAL_FONTS="${fonts}"
  # SDL itself takes X11 on some desktops that have both
  export SDL_VIDEO_DRIVER=''${SDL_VIDEO_DRIVER:-wayland,x11}
  [ -e /etc/fonts/fonts.conf ] || export FONTCONFIG_FILE="${fontconfig}"
''
