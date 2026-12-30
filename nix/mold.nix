# Links this repository's programs with mold: the packages of callCabal2nix, and all that a GHC of ghcWithPackages (a development shell's too) links.
# What nixpkgs packages keeps its own linker, and so stays in the binary cache.
{ mold, haskellLib }:
self: super:
let
  flags = [
    "-fuse-ld=mold"
    "-B${mold}/bin"
  ];
in
{
  linkWithMold = haskellLib.appendConfigureFlags (map (flag: "--ghc-option=-optl${flag}") flags);
  callCabal2nix =
    name: source: arguments:
    self.linkWithMold (super.callCabal2nix name source arguments);
  ghcWithPackages = super.ghcWithPackages.override {
    postBuild = "sed -i 's|-fuse-ld=gold|${toString flags}|' $out/lib/${self.ghc.haskellCompilerName}/lib/settings";
  };
}
