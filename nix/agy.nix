# The Antigravity CLI that relayer runs, pinned. An update is a bump of `version`, `buildID` and `hash` (the SHA-512 in
# https://antigravity-cli-auto-updater-974169037036.us-central1.run.app/manifests/linux_amd64.json), with relayer's `Conversation.decodedVersion`.
# Check it with relayer's tests, whose `AgySpec` runs this binary.
#
# The binary is patched (`agy-patches.hs`, which says what each patch does and fails the build when a byte it patches isn't
# the one it expects, as in another version it won't be): the CLI gives each MCP tool call 180 seconds unless the server's
# configuration says otherwise, which the servers an ACP client passes (`session/new`'s `mcpServers`) can't have, and
# `mcp_config.json`'s `timeoutSeconds` is not used for them; and it makes a request of its own for a conversation's title, tells
# a resumed conversation that its subagents were stopped, cuts a tool's result past 10240 characters, leaves a tool out when the tools' descriptions pass about 60000 bytes, limits the model's output to 65536 tokens whatever the request says, compacts the history by itself
# or drops its start past a token threshold, asks the model again with a message of its own after a stop for the safety filters or the output limit, and keeps no image of one past
# about 10 KB.
{
  stdenv,
  fetchurl,
  autoPatchelfHook,
  pkgs,
}:
stdenv.mkDerivation rec {
  pname = "antigravity-cli";
  version = "1.5.16";
  buildID = "5250855658717184";
  src = fetchurl {
    url = "https://storage.googleapis.com/antigravity-public/antigravity-cli/${version}-${buildID}/linux-x64/cli_linux_x64.tar.gz";
    hash = "sha512-Pe6fJuKYFW22c/bOKg9d/tWzAAbgTOuYCcaAcOe3F1h7M6PaD4vC7aRa+BpQvIsUyCsorlgyvP4+f9STlxF7MQ==";
  };
  sourceRoot = ".";
  nativeBuildInputs = [
    autoPatchelfHook
    (import ./program.nix pkgs "agy-patches" { main = ./agy-patches.hs; })
  ];
  dontStrip = true;
  installPhase = ''
    install -D antigravity $out/bin/agy
    agy-patches $out/bin/agy
  '';
  meta = {
    description = "Google's Antigravity CLI, the Gemini subscription's coding agent";
    mainProgram = "agy";
  };
}
