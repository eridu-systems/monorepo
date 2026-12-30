# mold for the sessions' GHC, which links for this processor alone: it is a tenth of what it is with all of them.
{ mold-unwrapped }:
mold-unwrapped.overrideAttrs (old: {
  cargoBuildFlags = [ "--package=mold-cli" ];
  cargoBuildNoDefaultFeatures = true;
  cargoBuildFeatures = [ "x86_64" ];
  stripAllList = [ "bin" ];
})
