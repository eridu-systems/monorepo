# The program that has sessions, whose statements may import `libraries` of `haskellPackages`, which are of ../../nix/interpreter.nix, and replumb's own.
{
  lib,
  bash,
  runCommand,
  makeBinaryWrapper,
}:
{
  haskellPackages,
  libraries ? _: [ ],
}:
let
  interpreter = haskellPackages.ghcWithPackages (
    packages: [ packages.replumb ] ++ libraries packages
  );
  libdir = "${interpreter}/lib/ghc-${haskellPackages.ghc.version}/lib";
in
runCommand "replumb"
  {
    nativeBuildInputs = [ makeBinaryWrapper ];
    meta.mainProgram = "replumb";
  }
  ''
    makeWrapper ${lib.getExe haskellPackages.replumb-daemon.programs.replumb} $out/bin/replumb \
      --set REPLUMB_PROGRAM $out/bin/replumb \
      --set NIX_GHC_LIBDIR ${libdir} \
      --set GHC_PACKAGE_PATH ${libdir}/package.conf.d \
      --set REPLUMB_COMMAND_WITHOUT GHC_PACKAGE_PATH:NIX_GHC_LIBDIR:REPLUMB_COMMAND_WITHOUT \
      --set-default LANG C.UTF-8 \
      --suffix PATH : ${lib.makeBinPath [ bash ]}
  ''
