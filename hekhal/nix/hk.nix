# hekhal in a window, as `hk` and `hekhal`: the program of a configuration, whose `main` may import `libraries`, with its fonts (./fonts.nix), what a shell does before it starts, and a program for the sessions of this machine, whose statements may import the libraries of `interpreter`, a GHC with replumb out of `sessionPackages`, which is of ../../nix/interpreter.nix. `try-window` is for a machine that nobody has tried it on.
{
  lib,
  runCommand,
  makeBinaryWrapper,
  callPackage,
  stdenv,
  elfutils,
}:
let
  window = callPackage ./window.nix { };
in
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
  hk = window {
    name = "hk";
    program = "${program}/bin/hk";
    inherit fonts drivers;
    before = "export HEKHAL_SESSION=${session}\n" + before;
  };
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
