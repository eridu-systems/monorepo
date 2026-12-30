# Claude Code, pinned: the native binary that Anthropic ships in the npm package of its Agent SDK. An update is a bump of `version` and `hash`
# (the `integrity` of `@anthropic-ai/claude-agent-sdk-linux-x64` in the registry), checked by ClaudeCodeSpec, which runs it.
{
  stdenv,
  fetchurl,
  autoPatchelfHook,
}:
stdenv.mkDerivation rec {
  pname = "claude-code";
  version = "0.3.321";
  src = fetchurl {
    url = "https://registry.npmjs.org/@anthropic-ai/claude-agent-sdk-linux-x64/-/claude-agent-sdk-linux-x64-${version}.tgz";
    hash = "sha512-i/Y8Ps4q68SRwWB54yFXyItBwn5YHIOYY4R1gla6p4UwF/pM+xxrHycv+yecbC7oU30ShuBYKWN9mRIZ/BCMqw==";
  };
  sourceRoot = "package";
  nativeBuildInputs = [ autoPatchelfHook ];
  # The CLI is a Bun single-file executable whose payload stripping would destroy.
  dontStrip = true;
  installPhase = "install -D claude $out/bin/claude";
  meta = {
    description = "Anthropic's Claude Code CLI, which serves the Anthropic subscription";
    mainProgram = "claude";
  };
}
