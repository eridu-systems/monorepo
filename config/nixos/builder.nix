# A machine that runs eridu's CI checks and builds what eridu-deploy deploys, over the mesh (nixos/wireguard.nix)
{
  config,
  lib,
  pkgs,
  loginKeys,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  # the machines that eridu-deploy deploys
  deployed = [
    "eridu"
    "ur"
  ];

  flakeCheck = pkgs.callPackage ./flake-check.nix { };

  # eridu's CI checks flakes here (flake-check.hs), as the forced command of its keys, given
  # `<flake url> fast|full` in SSH_ORIGINAL_COMMAND; the exit status is the result
  ciCheck = pkgs.writeShellApplication {
    name = "ci-check";
    runtimeInputs = [
      flakeCheck
      config.eridu.buildBudget.turn
    ];
    text = ''
      read -r flake level <<<"$SSH_ORIGINAL_COMMAND"
      [[ $flake =~ ^git\+https://private\.git\.eridu\.systems/[A-Za-z0-9._-]+\?ref=[A-Za-z0-9._/-]+\&rev=[0-9a-f]{40}$ ]] || exit 2
      [[ $level == fast || $level == full ]] || exit 2
      export HOME=/var/cache/ci

      build-turn 3000 1
      if [ "$level" = full ]; then flake-check "$flake" slow; else flake-check "$flake"; fi
    '';
  };
in
{
  imports = [ ./build-budget.nix ];
  # what is to go live, then the tests of what is
  eridu.buildBudget.first = [
    "deploy"
    "ci"
  ];

  # evaluates and builds the systems of `deployed` (nixos/deploy/deploy.sh)
  users.groups.deploy = { };
  users.users.deploy = {
    isSystemUser = true;
    group = "deploy";
    useDefaultShell = true;
    openssh.authorizedKeys.keys = lib.concatMap (
      name:
      map (key: ''restrict,from="${mesh.hosts.${name}.address}" ${key}'') (
        lib.attrValues mesh.hostKeys.${name}
      )
    ) deployed;
  };
  users.groups.ci = { };
  users.users.ci = {
    isSystemUser = true;
    group = "ci";
    useDefaultShell = true;
    openssh.authorizedKeys.keys = map (
      key: ''restrict,command="${lib.getExe ciCheck}" ${key}''
    ) loginKeys.ci;
  };
  nix.settings.keep-outputs = true;
  nix.settings.keep-derivations = true;
  services.openssh.settings.AllowUsers = [
    "ci@${mesh.hubAddress}"
  ]
  ++ map (name: "deploy@${mesh.hosts.${name}.address}") deployed;
}
