# Scintilla, the 12M-parameter BeeLLM (https://huggingface.co/schizophyllume/BeeLLM), on Discord.
{
  lib,
  pkgs,
  fill,
  ...
}:
let
  model = pkgs.fetchurl {
    url = "https://huggingface.co/schizophyllume/BeeLLM/resolve/f469ed610f716ae438c04c2bd04921fed7eabd55/BeeLLM-2.0-12M-Mood.gguf";
    hash = "sha256-GhZQfNKzNEySFge0fkzaL37m4fhgdnOczkb/eKpXW7k=";
  };
  port = 8081;
  directory = "/data/scintilla";
  dialect = import ../../../nix/dialect.nix;
  scintilla = pkgs.writers.writeHaskellBin "scintilla" {
    libraries = p: [
      p.aeson
      p.containers
      (import ./discord-haskell.nix { inherit pkgs; } p)
      p.http-client
      p.optparse-applicative
      p.text
    ];
    ghcArgs = [
      "-X${dialect.language}"
    ]
    ++ map (extension: "-X${extension}") dialect.extensions
    ++ dialect.ghcOptions
    ++ [
      "-optl-fuse-ld=mold"
      "-optl-B${pkgs.mold}/bin"
    ];
  } (builtins.readFile (fill ./scintilla.hs));
in
{
  systemd.services.bee-llama = {
    description = "llama-server for the bee";
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      ExecStart = "${lib.getExe' pkgs.llama-cpp "llama-server"} -m ${model} -c 4096 --host 127.0.0.1 --port ${toString port}";
      DynamicUser = true;
      Restart = "always";
      RestartSec = 10;
    };
  };

  users.users.scintilla = {
    isSystemUser = true;
    group = "scintilla";
  };
  users.groups.scintilla = { };

  # her login is the file `discord-token` there, put there by hand
  systemd.tmpfiles.rules = [ "d ${directory} 0700 scintilla scintilla -" ];

  systemd.services.scintilla = {
    description = "Scintilla, the bee on Discord";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [
      "network-online.target"
      "bee-llama.service"
    ];
    serviceConfig = {
      ExecStart = "${lib.getExe scintilla} ${directory}/discord-token http://127.0.0.1:${toString port}";
      User = "scintilla";
      Group = "scintilla";
      Restart = "always";
      RestartSec = 10;
      NoNewPrivileges = true;
      PrivateTmp = true;
      PrivateDevices = true;
      ProtectSystem = "strict";
      ProtectHome = true;
    };
  };
}
