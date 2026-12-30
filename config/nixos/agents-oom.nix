# The memory that the agents have together, in agents.slice, and systemd-oomd on it: which units it stops first under memory pressure.
{ config, lib, ... }:
let
  cfg = config.eridu.agentsOOM;
  preferences = lib.genAttrs cfg.omit (_: "omit") // lib.genAttrs cfg.avoid (_: "avoid");
in
{
  options.eridu.agentsMemory = {
    max = lib.mkOption {
      type = lib.types.str;
      description = "The memory that the agents have together. Past it, and `swap`, the kernel ends something of theirs and nothing else of the machine's.";
    };
    swap = lib.mkOption { type = lib.types.str; };
  };
  options.eridu.agentsOOM = {
    omit = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Units of the agents' slice that systemd-oomd never stops.";
    };
    avoid = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Units of the agents' slice that systemd-oomd stops only when no unit without a preference is left.";
    };
    pressureLimit = lib.mkOption {
      type = lib.types.str;
      default = "40%";
      description = "The memory pressure (PSI) of the agents' slice past which systemd-oomd stops a unit in it.";
    };
    pressureDuration = lib.mkOption {
      type = lib.types.str;
      default = "10s";
      description = "How long the slice's pressure stays past the limit before systemd-oomd stops a unit.";
    };
  };

  config = {
    systemd.oomd = {
      enable = true;
      settings.OOM.DefaultMemoryPressureDurationSec = cfg.pressureDuration;
    };
    systemd.slices.agents.sliceConfig = {
      ManagedOOMMemoryPressure = "kill";
      ManagedOOMMemoryPressureLimit = cfg.pressureLimit;
      MemoryMax = config.eridu.agentsMemory.max;
      MemorySwapMax = config.eridu.agentsMemory.swap;
    };
    systemd.services = lib.mapAttrs (_: preference: {
      serviceConfig.ManagedOOMPreference = preference;
    }) preferences;
  };
}
