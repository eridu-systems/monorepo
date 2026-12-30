# What starts a program with a window of hekhal's: with its fonts (./fonts.nix), and with `drivers` (./drivers.nix), if it has any, and a font for the title bar where the system has none that it can use.
{
  writeShellScript,
  writeText,
  lib,
}:
{
  name,
  program,
  fonts,
  drivers,
  before ? "",
}:
writeShellScript name ''
  ${import ./window-environment.nix {
    inherit fonts;
    fontconfig = writeText "fonts.conf" ''
      <fontconfig><dir>${fonts}</dir><cachedir prefix="xdg">fontconfig</cachedir></fontconfig>
    '';
  }}
  ${lib.optionalString (drivers != null) ''
    # The drivers of another system than NixOS can't be loaded here, as they are linked with that system's libraries.
    if [ -z "$VK_DRIVER_FILES" ] && [ ! -e /run/opengl-driver/share/vulkan ]; then
      export VK_DRIVER_FILES="${drivers}/share/vulkan/icd.d"
      # that of Windows is in two halves, the other of which WSL has
      [ ! -e /dev/dxg ] || export LD_LIBRARY_PATH=/usr/lib/wsl/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}
    fi
  ''}
  ${before}
  exec -a "$0" ${program} "$@"
''
