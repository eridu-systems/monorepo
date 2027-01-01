# Dictation: Mod+S (apps/desktop/niri.nix) starts listening and, pressed again, types what was said where the cursor is, as the operator would have typed it. Nothing leaves the machine.
{ pkgs, private, ... }:
let
  voxtype = pkgs.voxtype.override { vulkanSupport = true; };
  model = pkgs.fetchurl {
    url = "https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo-q5_0.bin";
    sha256 = "1qm7zxamlvac564c3270wqqqks5wc7532q3fqi01zbfmkiq22hir";
  };
  asTyped = pkgs.writeScript "as-typed" ''
    #!${pkgs.perl}/bin/perl -0777 -p -CSA
    s/^\s+|\s+$//g;
    s/\s*\n\s*/ /g;
    s/’/'/g;
    ${private.dictation.asTyped}
  '';
  settings = (pkgs.formats.toml { }).generate "voxtype.toml" {
    engine = "whisper";
    state_file = "auto";
    hotkey.enabled = false;
    audio = {
      device = "default";
      sample_rate = 16000;
      max_duration_secs = 600;
      feedback.enabled = true;
    };
    whisper = {
      model = "${model}";
      language = "en";
      translate = false;
      on_demand_loading = true; # the graphics card's memory is the models' and the screen's otherwise
      initial_prompt = private.dictation.prompt;
    };
    osd.enabled = false; # nixpkgs' package has none, and it is started again each second
    output = {
      mode = "type";
      fallback_to_clipboard = true;
      type_delay_ms = 0;
      notification = {
        on_recording_start = false;
        on_recording_stop = false;
        on_transcription = false;
      };
      post_process = {
        command = "${asTyped}";
        timeout_ms = 2000;
      };
    };
  };
in
{
  environment.systemPackages = [ voxtype ];

  systemd.user.services.voxtype = {
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    unitConfig.ConditionEnvironment = "WAYLAND_DISPLAY";
    serviceConfig = {
      ExecStart = "${voxtype}/bin/voxtype --config ${settings} daemon";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };
}
