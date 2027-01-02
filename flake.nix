# The one flake of the repository: every project, and the machines.
{
  description = "Eridu Systems' software and machines";

  inputs = {
    # For what we write. The machines have `nixpkgs-machines`.
    # From haskell-updates, for the black-hole fixes of GHC 9.12.5 (GHC #26324): back to nixos-unstable once its ghc9125 is the release, as the last of them is missing from 9.12.5-rc4.
    nixpkgs.url = "github:NixOS/nixpkgs/1c2c156541c156e5e729a9dcb542054b1abd4ae8";
    nixpkgs-machines.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    wrappers.url = "github:lassulus/wrappers";
    impermanence.url = "github:nix-community/impermanence";

    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs-machines";

    lanzaboote.url = "github:nix-community/lanzaboote";
    lanzaboote.inputs.nixpkgs.follows = "nixpkgs-machines";
    lanzaboote.inputs.pre-commit.follows = "";

    simple-nixos-mailserver.url = "gitlab:simple-nixos-mailserver/nixos-mailserver/main";
    simple-nixos-mailserver.inputs.nixpkgs.follows = "nixpkgs-machines";

    # nixpkgs' own fetches shaderc while it builds with Vulkan, until the fix on its master is in the channel.
    llama-cpp.url = "github:ggml-org/llama.cpp";
    llama-cpp.inputs.nixpkgs.follows = "nixpkgs-machines";

    # as it is released, with its filters, which are only as new as the lock
    ublock-origin-lite.url = "github:uBlockOrigin/uBOL-home";
    ublock-origin-lite.flake = false;
  };

  outputs =
    inputs@{ self, nixpkgs, ... }:
    let
      system = "x86_64-linux";
      inherit (nixpkgs) lib;

      # One for all projects, as each more costs an evaluation 100 MB.
      pkgs = import nixpkgs {
        inherit system;
        overlays = [
          (import ./nix/hackage-in-pieces.nix)
          (import ./nix/overlay.nix)
        ];
      };

      # A project's `outputs.nix` is a flake's outputs function, whose `self` is the project's directory alone, so that a change elsewhere rebuilds nothing of it.
      project =
        directory: arguments:
        let
          flake =
            import (directory + "/outputs.nix") (arguments // { self = flake; })
            // removeAttrs self.sourceInfo [ "outPath" ]
            // {
              outPath = directory;
            };
        in
        flake;

      projects = {
        dub = import ./nix/project.nix pkgs [ "dub" ];
        facetious = import ./nix/project.nix pkgs [ "facetious" ];
        haskcord = import ./nix/project.nix pkgs [ "haskcord" ];
        hekhal = project ./hekhal { inherit pkgs; };
        kushim = import ./nix/project.nix pkgs [ "kushim" ];
        merkavah = project ./merkavah { inherit pkgs; };
        nisaba = import ./nix/project.nix pkgs [ "nisaba" ];
        relayer = project ./relayer { inherit pkgs; };
        replumb = project ./replumb { inherit pkgs; };
        config = configWith ./config/example;
      };

      configWith =
        private:
        project ./config (
          inputs
          // {
            inherit private;
            inherit (projects)
              hekhal
              kushim
              merkavah
              relayer
              ;
            nixpkgs = inputs.nixpkgs-machines;
          }
        );

      # All projects' packages, say, as `hekhal`, `hekhal-this` and `hekhal-that`.
      every =
        output:
        lib.foldl' lib.attrsets.unionOfDisjoint { } (
          lib.mapAttrsToList (
            project: flake:
            lib.mapAttrs' (
              name:
              lib.nameValuePair (
                if name == "default" then
                  project
                else if lib.hasPrefix "${project}-" name then
                  name
                else
                  "${project}-${name}"
              )
            ) (flake.${output}.${system} or { })
          ) projects
        );
    in
    {
      packages.${system} = every "packages";
      devShells.${system} = every "devShells";
      checks.${system} = every "checks" // import ./nix/checks.nix { inherit pkgs self; };
      slowChecks.${system} = every "slowChecks";
      legacyPackages.${system} = {
        config = projects.config.legacyPackages.${system};
        merkavah = projects.merkavah.legacyPackages.${system};
        # Scripts that run the tests of a project, whose arguments are tasty's.
        tests = lib.mapAttrs (
          project: flake:
          pkgs.symlinkJoin {
            name = "${project}-tests";
            paths = lib.attrValues (flake.tests.${system} or { });
          }
        ) projects;
      };
      inherit (projects.merkavah) lib;
      inherit (projects.config) formatter nixosConfigurations;

      # The machines with their real values, which only they can fetch. As an input, it would leave the flake without a `rev` whenever it's overridden.
      ours =
        let
          config = configWith (
            builtins.fetchGit {
              url = "https://private.git.eridu.systems/private";
              rev = "3d41bb50ea39b16f70c28aa3756078801ff065e4";
            }
          );
        in
        {
          inherit (config) nixosConfigurations;
          config = config.legacyPackages.${system};
        };
    };
}
