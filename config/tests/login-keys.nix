# Throwaway keys for the users of nixos/logins.nix and nixos/git-ssh.nix: the agents' key, and three for sudoer.
{ pkgs }:
let
  keygen =
    name:
    pkgs.runCommand "ssh-key-${name}" { nativeBuildInputs = [ pkgs.openssh ]; } ''
      mkdir $out
      ssh-keygen -q -t mldsa44-ed25519 -N "" -C test -f $out/key
    '';
  agentKey = keygen "agent";
  firstKey = keygen "first";
  secondKey = keygen "second";
  thirdKey = keygen "third";
in
{
  inherit
    agentKey
    firstKey
    secondKey
    thirdKey
    ;
  loginKeys = {
    agent = "${agentKey}/key.pub";
    sudoer =
      pkgs.runCommand "sudoer-keys" { }
        "cat ${firstKey}/key.pub ${secondKey}/key.pub ${thirdKey}/key.pub > $out";
    subagents = "${keygen "subagents"}/key.pub";
    ci = [ ];
  };
}
