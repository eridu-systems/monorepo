# The skills that all agents have: those here, and those that aren't public.
{ pkgs, private }:
pkgs.symlinkJoin {
  name = "skills";
  paths = [
    ./skills
    private.skills
  ];
}
