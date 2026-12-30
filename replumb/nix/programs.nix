# The programs that replumb has built in (`Replumb.BuildTime`), which every build of it needs.
pkgs: [
  pkgs.ripgrep
  # alone, as util-linux has a hundred more, and what those need
  (pkgs.runCommand "starters" { } ''
    install -Dt $out/bin ${pkgs.util-linuxMinimal}/bin/{prlimit,setsid}
  '')
]
