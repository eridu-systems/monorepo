# What an agent's program and its session have beside merkavah, from a set that has merkavah's packages: the tasks and what else is here, MCP servers, and the merge runner's.
# `checked` of ours is the package with its tests (./checks.nix).
packages:
let
  pkgs = packages.callPackage ({ pkgs }: pkgs) { };
  haskell = pkgs.haskell.lib;
  own =
    name: root: arguments: more:
    let
      package = haskell.dontCheck (
        packages.callCabal2nix name (import ../../../../nix/source.nix pkgs.lib name root) arguments
      );
    in
    package.overrideAttrs (previous: {
      passthru = previous.passthru // {
        checked = haskell.overrideCabal package (
          _:
          {
            src = root;
            doCheck = true;
          }
          // more
        );
      };
    });
  eridu-workers = own "eridu-workers" ./. { } {
    testToolDepends = [
      pkgs.gitMinimal
      pkgs.util-linux
    ];
    # a fake model
    postPatch = "cp ${../../../../merkavah/test/FakeServer.hs} test/FakeServer.hs";
  };
in
[
  eridu-workers
  packages.merkavah-mcp
  (own "eridu-merge-runner" ../../merge-runner { inherit eridu-workers; } {
    testToolDepends = [ pkgs.gitMinimal ];
  })
]
