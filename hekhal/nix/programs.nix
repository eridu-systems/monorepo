# The programs that hekhal has built in (`Replumb.BuildTime`), which every build of it needs.
pkgs: [
  # without xdg-utils, which would guess at the type of what is copied: that is told
  (pkgs.wl-clipboard.overrideAttrs { postInstall = ""; })
  pkgs.xclip
]
