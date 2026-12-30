# The tests of what a system has of ours, without which none is built. No program waits for them.
{ merkavah, ... }:
{
  system.checks = map (name: merkavah.legacyPackages.x86_64-linux.unoptimised.${name}.tested) [
    "eridu-feedback"
    "eridu-merge-runner"
    "eridu-publish"
    "eridu-secrets"
    "eridu-workers"
  ];
}
