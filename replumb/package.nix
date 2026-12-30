# Haskell sessions, and what one imports.
pkgs: {
  depends = [
    "aeson"
    "array"
    "async"
    "bytestring"
    "cborg"
    "containers"
    "crypton"
    "deepseq"
    "directory"
    "dub"
    "exceptions"
    "filepath"
    "ghc"
    "ghc-boot"
    "ghc-boot-th"
    "ghc-paths"
    "ghci"
    "memory"
    "process"
    "replumb-wire"
    "serialise"
    "stm"
    "template-haskell"
    "text"
    "time"
    "transformers"
    "unix"
    "unliftio-core"
  ];
  # `ioConfiguration` repeats the extensions for the interpreter.
  extensions = [
    "OverloadedLabels"
    "TemplateHaskell"
  ];
  path = import ./nix/programs.nix pkgs;
  tests = {
    depends = [
      "tasty"
      "tasty-hunit"
      "temporary"
    ];
    plugins = [ "Replumb.Internal.Rewrite" ];
    options = [
      "-with-rtsopts=-M3g -T -N4"
      "-fkeep-cafs"
    ];
    path = [
      pkgs.gitMinimal
      pkgs.nix
      pkgs.openssh
      pkgs.stdenv.cc
    ];
    environment.TZ = "UTC";
    interprets = true;
    # They make sessions, which load all of the library, so every change runs them again.
    slow = [
      "BindingSpec"
      "CodeSpec"
      "CommandSpec"
      "DisplaySpec"
      "DocumentationSpec"
      "ErrorSpec"
      "GenerationSpec"
      "GitSpec"
      "MemorySpec"
      "ModuleSpec"
      "PartSpec"
      "ProcessOutputSpec"
      "PromptSpec"
      "RewriteSpec"
      "SearchSpec"
      "SessionSpec"
      "StatementSpec"
    ];
    # They start `nix`.
    outside = [
      "NixSpec"
      "ScopeSpec"
    ];
  };
}
