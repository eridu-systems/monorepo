# Nix as every machine has it, eridu included.
{
  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];
  nix.settings.http-connections = 64;
  nix.settings.max-substitution-jobs = 32;

  # `nix run eridu#relayer`, `nix run eridu#config.imv`
  nix.registry.eridu.to = {
    type = "git";
    url = "https://private.git.eridu.systems/eridu";
    shallow = true;
  };
}
