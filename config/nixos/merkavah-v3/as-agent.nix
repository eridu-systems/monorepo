# The command line that runs `command` as the agent `name`, in a unit of its own with a /tmp of its own. `agents` are as in ./check.nix, and `properties` more of the unit's.
{ lib, coreutils }:
agents: name: properties: command:
let
  inherit (agents.${name}) environment;
in
lib.escapeShellArgs (
  [
    "systemd-run"
    "--quiet"
    "--wait"
    "--pipe"
    "--collect"
  ]
  ++ map (property: "--property=${property}") [
    "User=${name}"
    "Group=${name}"
    "UMask=0027"
    "MemoryMax=2G"
    "RuntimeMaxSec=600"
    "NoNewPrivileges=true"
    "PrivateTmp=true"
    "ProtectSystem=strict"
    "ReadWritePaths=${dirOf environment.MERKAVAH_LEDGER}"
  ]
  ++ map (property: "--property=${property}") properties
  ++ lib.mapAttrsToList (variable: value: "--setenv=${variable}=${value}") (
    environment
    // {
      LANG = "C.UTF-8";
      PATH = lib.makeBinPath [ coreutils ];
    }
  )
  ++ [ "--" ]
  ++ command
)
