# Vulkan's drivers for a machine that has none that a program of Nix's can load: those of its GPU, that of Windows for WSL, and one that draws on the processor. Mesa as nixpkgs has it brings LLVM, X11 and Python along, ten times as much.
{
  lib,
  symlinkJoin,
  mesa,
  elfutils,
  libdrm,
  libxml2,
}:
let
  drivers =
    {
      vulkan,
      gallium ? [ ],
      flags ? [ ],
    }:
    (mesa.override {
      galliumDrivers = gallium;
      vulkanDrivers = vulkan;
      vulkanLayers = [ ];
      eglPlatforms = [
        "wayland"
        "x11"
      ];
      elfutils = elfutils.override { enableDebuginfod = false; };
      # what it has for old GPUs of Intel's is of no use to these drivers, and needs the names of all PCI devices
      libdrm = libdrm.override { withIntel = false; };
    }).overrideAttrs
      (old: {
        outputs = [ "out" ];
        separateDebugInfo = false;
        mesonAutoFeatures = "auto";
        # the later of two is used
        mesonFlags =
          old.mesonFlags
          ++ map (name: lib.mesonBool name false) [
            "gallium-extra-hud"
            "gallium-rusticl"
            "install-mesa-clc"
            "install-precomp-compiler"
            "teflon"
          ]
          ++ map (name: lib.mesonEnable name false) [
            "egl"
            "gbm"
            "glvnd"
            "glx"
          ]
          ++ [ (lib.mesonOption "tools" "") ]
          ++ flags;
        buildInputs = old.buildInputs ++ [ libxml2 ];
        env = old.env // {
          NIX_LDFLAGS = "--gc-sections";
        };
        stripAllList = [ "lib" ];
        postInstall = "rm -rf $out/bin $out/lib/libspirv_to_dxil.*";
        postFixup = "";
        passthru = { };
      });
in
symlinkJoin {
  name = "vulkan-drivers";
  paths = [
    (drivers {
      vulkan = [
        "amd"
        "intel"
        "intel_hasvk"
        "microsoft-experimental"
        "nouveau"
      ];
      flags = [ (lib.mesonBool "amd-use-llvm" false) ];
    })
    # with only as much of LLVM in it as it needs
    (drivers {
      vulkan = [ "swrast" ];
      gallium = [ "llvmpipe" ];
      flags = [ (lib.mesonEnable "shared-llvm" false) ];
    })
  ];
}
