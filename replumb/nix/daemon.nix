# The program that has sessions, whose statements may import `libraries` and replumb's own.
{
  lib,
  bash,
  runCommand,
  makeBinaryWrapper,
}:
{
  haskellPackages,
  ghcWithPackages ? haskellPackages.ghcWithPackages,
  libraries ? _: [ ],
}:
let
  interpreter = ghcWithPackages (packages: [ packages.replumb ] ++ libraries packages);
  libdir = "${interpreter}/lib/ghc-${haskellPackages.ghc.version}/lib";
in
runCommand "replumb"
  {
    nativeBuildInputs = [ makeBinaryWrapper ];
    meta.mainProgram = "replumb";
  }
  ''
    makeWrapper ${lib.getExe' haskellPackages.replumb-daemon "replumb"} $out/bin/replumb \
      --set REPLUMB_PROGRAM $out/bin/replumb \
      --set NIX_GHC_LIBDIR ${libdir} \
      --set GHC_PACKAGE_PATH ${libdir}/package.conf.d \
      --set REPLUMB_COMMAND_WITHOUT GHC_PACKAGE_PATH:NIX_GHC_LIBDIR:REPLUMB_COMMAND_WITHOUT \
      --set-default LANG C.UTF-8 \
      --suffix PATH : ${lib.makeBinPath [ bash ]}
  ''
