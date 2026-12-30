# What apps/ and nixos/ share: colour conversions, the theme and the displays.
{ pkgs, private }:
{
  color = import ./color.nix { inherit (pkgs) lib; };
  theme = import ./theme.nix { inherit pkgs private; };
  inherit (private) display;
}
