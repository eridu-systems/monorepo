# Claude Code with the text it injects into the model's requests taken out ("claude-code-patch.py" says what, and fails the build
# when the pinned version no longer has the code it patches), as its user, relayer or merkavah, needs it.
{
  stdenv,
  python3,
  claude-code,
  user,
}:
stdenv.mkDerivation {
  pname = "claude-code-for-${user}";
  inherit (claude-code) version;
  dontUnpack = true;
  nativeBuildInputs = [ python3 ];
  dontFixup = true;
  installPhase = ''
    install -D ${claude-code}/bin/claude $out/bin/claude
    python3 ${./claude-code-patch.py} ${user} $out/bin/claude
  '';
  # Every module runs from its bytecode: the one miss is Bun's own, in the unpatched executable too.
  doInstallCheck = true;
  installCheckPhase = ''
    misses=$(HOME=$TMPDIR ANTHROPIC_API_KEY=none ANTHROPIC_BASE_URL=http://127.0.0.1:1 CLAUDE_CODE_MAX_RETRIES=0 BUN_JSC_verboseDiskCache=1 \
      timeout 60 $out/bin/claude -p hi --tools "" --setting-sources "" 2>&1 | grep -c "Cache miss" || true)
    [ "$misses" = 1 ] || { echo "$misses modules have no valid bytecode, not 1"; exit 1; }
  '';
  meta = {
    description = "Claude Code without the text it adds to what the model is sent";
    mainProgram = "claude";
  };
}
