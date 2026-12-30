#!/bin/sh
# Installs merkavah for you, and sets up an agent: curl -fsSL @url@/install | sh
# It writes only to your home, and needs no root. All of it is in ~/.local/share/merkavah/program, a directory for each version. What a window needs comes first, and the rest while it asks.
set -eu

say() { printf '%s\n' "$*" >&2; }

# a function, so that nothing runs of a script that arrived in part
main() {
  case "$(uname -s) $(uname -m)" in
    "Linux x86_64") ;;
    *) say "merkavah runs on Linux on x86_64 so far, and this is $(uname -s) on $(uname -m)."; exit 1 ;;
  esac
  program=${XDG_DATA_HOME:-$HOME/.local/share}/merkavah/program
  case "$program" in *:*) say "merkavah can't be in $program, as programs aren't found in a directory with a colon in its name."; exit 1 ;; esac
  mkdir -p "$program"
  if [ ! -e "$program/@version@" ]; then
    new=$program/.new
    rm -rf "$new"
    mkdir "$new"
    trap 'rm -rf "$new"' EXIT
    curl -fsSL -o "$new/archive" @url@/merkavah-@version@.tar
    [ "$(sha256sum < "$new/archive" | cut -d' ' -f1)" = @hash@ ] || { say 'The download is damaged. Nothing is installed.'; exit 1; }
    tar xf "$new/archive" -C "$new"
    rm "$new/archive"
    mv "$new" "$program/@version@"
    trap - EXIT
  fi
  "$program/@version@/programs/fetch" window > /dev/null
  [ -e "$program/current" ] || ln -sfn @version@ "$program/current"
  mkdir -p "$HOME/.local/bin"
  if [ -L "$HOME/.local/bin/merkavah" ] || [ ! -e "$HOME/.local/bin/merkavah" ]; then ln -sfn "$program/current/bin/merkavah" "$HOME/.local/bin/merkavah"; fi
  exec "$program/@version@/bin/merkavah" init < /dev/tty
}

main
