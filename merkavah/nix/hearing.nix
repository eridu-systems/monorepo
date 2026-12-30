# What agents hear with: transcribe.cpp, two models that write down words, each in the languages it knows, one that tells voices apart and one that tells languages.
{ pkgs }:
let
  inherit (pkgs) lib;
  transcribe-cpp = pkgs.stdenv.mkDerivation (package: {
    pname = "transcribe-cpp";
    version = "0.6.0";
    src = pkgs.fetchFromGitHub {
      owner = "handy-computer";
      repo = "transcribe.cpp";
      tag = "v${package.version}";
      hash = "sha256-ExSBAUURQoSt5wpiyPzTqJWJgsoa3u36v8/FHhbw3nY=";
    };
    nativeBuildInputs = [ pkgs.cmake ];
    # ggml leaves these out of a build that is to be reproducible, and is four times as slow without them
    cmakeFlags = [
      (lib.cmakeBool "TRANSCRIBE_BUILD_TESTS" false)
    ]
    ++ map (set: lib.cmakeBool "GGML_${set}" true) [
      "SSE42"
      "AVX"
      "AVX2"
      "BMI2"
      "FMA"
      "F16C"
    ];
    installPhase = "install -D bin/transcribe-cli -t $out/bin";
    meta.mainProgram = "transcribe-cli";
  });
  model =
    name: revision: hash:
    pkgs.fetchurl {
      url = "https://huggingface.co/handy-computer/${name}-gguf/resolve/${revision}/${name}-Q8_0.gguf";
      inherit hash;
    };
in
pkgs.linkFarm "hearing" {
  transcribe-cli = lib.getExe transcribe-cpp;
  "cohere.gguf" =
    model "cohere-transcribe-2.0-nano" "e964315c3683c5c767418452ccce0819f455ac11"
      "sha256-KvsWvOA+dfLCWu/D28Dquoc0qYpt2zu6UBR9a2/LzYk=";
  "parakeet.gguf" =
    model "parakeet-ultra" "a1539be1b849ea7463b88343e5277b373d0c4ea9"
      "sha256-AHpZdh6SWHefGJ3zlrUNErg7tbeeZt9LlVwjDS8qClk=";
  "voices.gguf" =
    model "Nemotron-3-Diarization" "dfb4385f5adcd8a108821404b787dbf3835b4590"
      "sha256-i7bbs94QyU8rQT6D4CGfanxKhuOpvjB04rRuF7l3ACg=";
  "languages.gguf" =
    model "lang-id-voxlingua107-ecapa" "e59f0f3847e77723b7d58447ef9456fa0c7e9436"
      "sha256-Bj5ssK89Uwhfx9aDVt/eXs7i/6e8eYVffk/5MAgb/jo=";
}
// {
  # for a test: two people who talk into each other's sentences
  twoVoices = "${transcribe-cpp.src}/samples/multitalker-2spk-mix.wav";
}
