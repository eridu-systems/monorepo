# Google Colab's command for the agents of merkavah-v3, with one Google login for all of them: the file that `sudo colab-login` writes, which the group `colab` reads.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  package = pkgs.callPackage ./package.nix { };
  directory = "/data/colab";
  credentials = "${directory}/credentials.json";
  # --auth adc takes the shared file as an authorized-user login (its refresh token), as colab's own OAuth keeps its token in an OS keyring, which a headless agent has none of
  colab = pkgs.writeShellScriptBin "colab" ''
    export GOOGLE_APPLICATION_CREDENTIALS=${credentials}
    exec ${package}/bin/colab --auth adc "$@"
  '';
  login = pkgs.writeShellApplication {
    name = "colab-login";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      umask 027
      ${(pkgs.python3.withPackages (_: [ package ])).interpreter} -I -c '
      import json, sys
      from colab_cli import auth
      client = json.loads(auth.resources.files("colab_cli").joinpath("oauth_config.json").read_text())
      credentials = json.loads(auth._run_remote_flow(client).to_json())
      credentials["type"] = "authorized_user"
      with open(sys.argv[1], "w") as file:
          json.dump(credentials, file)
      ' ${credentials}.new
      chgrp colab ${credentials}.new
      mv ${credentials}.new ${credentials}
    '';
  };
  agents = lib.attrNames config.eridu.agentPrograms;
in
{
  users.groups.colab = { };
  users.users = lib.genAttrs agents (_: {
    extraGroups = [ "colab" ];
  });
  systemd.tmpfiles.rules = [ "d ${directory} 0750 root colab -" ];
  systemd.services = lib.genAttrs' agents (
    name: lib.nameValuePair "merkavah-v3-${name}" { path = [ colab ]; }
  );
  environment.systemPackages = [ login ];
}
