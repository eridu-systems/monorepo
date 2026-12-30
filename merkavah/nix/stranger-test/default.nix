# The programs of the tests of the installer: `api` is the model, `dialogue` and `window` do what a person would.
pkgs:
let
  program = import ../../../nix/program.nix pkgs;
in
{
  api = program "api" {
    main = ./api.hs;
    libraries = p: [
      p.aeson
      p.http-types
      p.wai
      p.warp
    ];
  };
  dialogue = program "dialogue" {
    main = ./dialogue.hs;
    modules = [ ./Terminal.hs ];
  };
  window = program "window" {
    main = ./window.hs;
    modules = [ ./Terminal.hs ];
  };
}
