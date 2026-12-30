# git for a machine without Nix (./bundle.nix): it finds its other programs from where it is, and has /bin/sh run what is the shell's. It speaks English, and neither serves nor sends mail.
{ gitMinimal }:
(gitMinimal.override { nlsSupport = false; }).overrideAttrs (old: {
  makeFlags = old.makeFlags ++ [
    "RUNTIME_PREFIX=1"
    # from there, where configure has the whole paths
    "gitexecdir=libexec/git-core"
    "template_dir=share/git-core/templates"
    "SHELL_PATH=/bin/sh"
  ];
  # else the scripts name the store's shell, sed and grep
  dontPatchShebangs = true;
  postInstall = "";
  postFixup = "";
  doInstallCheck = false;
  disallowedReferences = [ ];
  outputs = [ "out" ];
})
