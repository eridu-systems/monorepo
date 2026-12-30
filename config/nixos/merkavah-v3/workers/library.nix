# What an agent's program and its session have beside merkavah, from a set that has merkavah's packages: the tasks and what else is here, MCP servers, and the merge runner's. Their tests run when they are built.
packages:
let
  built =
    package: more:
    package.override (previous: {
      mkDerivation =
        arguments:
        previous.mkDerivation (
          arguments
          // {
            enableLibraryProfiling = false; # merkavah's have none
            doHaddock = false;
          }
          // more
        );
    });
  programs = packages.callPackage ({ gitMinimal, util-linux }: {
    inherit gitMinimal util-linux;
  }) { };
  eridu-workers = built (packages.callCabal2nix "eridu-workers" ./. { }) {
    testToolDepends = [
      programs.gitMinimal
      programs.util-linux
    ];
    # a fake model
    postPatch = "cp ${../../../../merkavah/test/FakeServer.hs} test/FakeServer.hs";
  };
in
[
  eridu-workers
  packages.merkavah-mcp
  (built (packages.callCabal2nix "eridu-merge-runner" ../../merge-runner { inherit eridu-workers; }) {
    testToolDepends = [ programs.gitMinimal ];
  })
]
