# Tries the installer as a stranger has it, on the desktop of who runs it, in a home of its own, so that it doesn't touch the merkavah that they have. It takes the keys of the environment along. All of it is gone afterwards.
{
  writeShellApplication,
  coreutils,
  curl,
  python3,
  site,
}:
let
  port = "8519";
in
writeShellApplication {
  name = "merkavah-try";
  runtimeInputs = [
    coreutils
    curl
    python3
  ];
  text = ''
    if [ -z "''${WAYLAND_DISPLAY-}" ]; then echo 'Run this in a terminal of your desktop.' >&2; exit 1; fi
    home=$HOME/.cache/merkavah-try
    runtime=$XDG_RUNTIME_DIR/merkavah-try
    if [ -e "$home" ] || [ -e "$runtime" ]; then echo "Another trial runs, or was killed: delete $home and $runtime first." >&2; exit 1; fi
    mkdir -p "$home/work"
    mkdir -m 700 "$runtime"
    case $WAYLAND_DISPLAY in /*) display=$WAYLAND_DISPLAY ;; *) display=$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY ;; esac
    # what isn't of a stranger's goes. The key stays where it is, as the arguments of systemd-run are in the journal.
    while IFS= read -r -d "" variable; do
      case ''${variable%%=*} in
        HOME | LANG | PATH | TERM | XDG_RUNTIME_DIR | ANTHROPIC_API_KEY | ANTHROPIC_BASE_URL | OPENAI_API_KEY | OPENROUTER_API_KEY) ;;
        *) unset "''${variable%%=*}" 2> /dev/null || true ;;
      esac
    done < <(env -0)
    environment=(HOME="$home" USER="$(id -un)" XDG_RUNTIME_DIR="$runtime" WAYLAND_DISPLAY="$display" PATH="$home/.local/bin:$PATH")
    # in a slice, which ends with all that is in it, the window too
    within() {
      systemd-run --user --quiet --collect --scope --slice=merkavah-try env "''${environment[@]}" "$@"
    }
    python3 -m http.server --bind 127.0.0.1 --directory ${site "http://127.0.0.1:${port}"} ${port} > /dev/null 2>&1 &
    server=$!
    finish() {
      cd /
      kill "$server" || true
      systemctl --user stop merkavah-try.slice
      chmod -R u+rwx "$home" "$runtime"
      rm -rf "$home" "$runtime"
    }
    trap finish EXIT
    until curl -fs -o /dev/null http://127.0.0.1:${port}/install; do sleep 0.2; done
    cd "$home/work"
    within sh -c 'curl -fsSL http://127.0.0.1:${port}/install | sh'
    while :; do
      printf '\nThis is a trial, in %s. Enter begins another conversation, as the command merkavah does; q ends the trial and deletes all of it. ' "$home"
      read -r answer || break
      [ "$answer" != q ] || break
      within merkavah || true
    done
  '';
}
