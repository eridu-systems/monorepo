# the machines that build for the others, and how they are used (nixos/builds.nix); they are the mesh's hostnames
# (mesh.nix in the repository private)
{
  mattock = {
    maxJobs = 8;
    speedFactor = 25;
    supportedFeatures = [
      "ca-derivations"
      "kvm"
      "big-parallel"
      "nixos-test"
    ];
  };
  # its 8 GB can't hold a build beside what it serves
  eridu = {
    maxJobs = 1;
    speedFactor = 4;
    preferLocalBuildOnly = true;
    memoryMax = "1G";
  };
}
