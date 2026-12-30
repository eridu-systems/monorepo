# What the pin's package set has besides nixpkgs' own. Through packageOverrides, not haskellPackages.extend, so that every package set keeps its override (the slim interpreter's set is one).
final: prev: {
  # GHC links its shared libraries with gold, which writes version index 0 (VER_NDX_LOCAL) for every defined symbol without a version of its own;
  # stock mold and lld refuse such a library ("invalid version index 0 for defined symbol").
  mold-unwrapped = prev.mold-unwrapped.overrideAttrs (old: {
    patches = old.patches or [ ] ++ [ ./mold-gold-versym.patch ];
  });
  haskell = prev.haskell // {
    packageOverrides = prev.lib.composeManyExtensions [
      (prev.haskell.packageOverrides or (_: _: { }))
      (import ./haskell-overrides.nix {
        inherit (final) lib;
        pkgs = final;
        haskellLib = final.haskell.lib.compose;
      })
      (import ./mold.nix {
        inherit (final) mold;
        haskellLib = final.haskell.lib.compose;
      })
    ];
  };
}
