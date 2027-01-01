# hekhal in a window, as `hk` and `hekhal`: the program of a configuration, whose `main` may import `libraries`, with its fonts (./fonts.nix), what a shell does before it starts, and a program for the sessions of this machine, whose statements may import the libraries of `interpreter`, a GHC with replumb out of `sessionPackages`, which is of ../../nix/interpreter.nix. `try-window` is for a machine that nobody has tried it on.
{
  lib,
  runCommand,
  makeBinaryWrapper,
  callPackage,
  stdenv,
  elfutils,
  writeShellScript,
  writeText,
}:
{
  haskellPackages,
  main,
  fonts,
  # null where the system always has its own, as NixOS does
  drivers ? callPackage ./drivers.nix { },
  before ? "",
  libraries ? _: [ ],
  sessionLibraries ? _: [ ],
  sessionPackages,
  interpreter ? sessionPackages.ghcWithPackages (
    packages: [ packages.replumb ] ++ sessionLibraries packages
  ),
}:
let
  compiler = haskellPackages.ghcWithPackages (
    packages:
    [
      packages.hekhal-native
    ]
    ++ libraries packages
  );
  # GHC's runtime links elfutils, which takes curl and OpenSSL along to fetch debug information. The path without that is as long.
  program = runCommand "hk-program" { nativeBuildInputs = [ compiler ]; } ''
    mkdir -p $out/bin objects
    ghc -XGHC2024 -XOverloadedStrings -XOverloadedRecordDot -Wall -Werror -threaded "-with-rtsopts=-A64m -I0 -xn -N2" -outputdir objects -o $out/bin/hk ${main}
    sed -i 's|${lib.getLib elfutils}|${
      lib.getLib (elfutils.override { enableDebuginfod = false; })
    }|g' $out/bin/hk
  '';
  libdir = "${interpreter}/lib/ghc-${sessionPackages.ghc.version}/lib";
  # with a font for the title bar where the system has none that it can use
  hk = writeShellScript "hk" ''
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
    export HEKHAL_SESSION=${session}
    ${before}
    exec -a "$0" ${program}/bin/hk "$@"
  '';
  session = runCommand "replumb-session" { nativeBuildInputs = [ makeBinaryWrapper ]; } ''
    makeWrapper ${sessionPackages.replumb-session.programs.replumb-session}/bin/replumb-session $out \
      --set NIX_GHC_LIBDIR ${libdir} \
      --set GHC_PACKAGE_PATH ${libdir}/package.conf.d \
      --unset VK_DRIVER_FILES
  '';
in
runCommand "hk"
  {
    meta.mainProgram = "hk";
    disallowedRequisites = [
      haskellPackages.ghc
      stdenv.cc.cc
      (lib.getLib elfutils)
    ];
  }
  ''
    install -D ${hk} $out/bin/hk
    ln -s hk $out/bin/hekhal
    install ${./try-window.sh} $out/bin/try-window
    substituteInPlace $out/bin/try-window --replace-fail '@hk@' $out/bin/hk
    patchShebangs $out/bin
  ''
