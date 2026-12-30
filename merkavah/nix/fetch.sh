#!/bin/sh
# fetch PIECE: has a piece of merkavah that isn't here yet, and says meanwhile how many bytes have come, of how many. With the last one, `rest`, this version is the one in use.
set -eu
trap '' PIPE
here=$(readlink -f "$0")
here=${here%/*/*}
piece=$here/pieces/$1
program=${here%/*}
version=${here##*/}

if [ ! -e "$piece" ]; then
  read -r hash bytes < "$piece.wanted"
  arrived() { stat -c %s "$piece.arriving" 2> /dev/null || echo 0; }
  if [ "$(arrived)" != "$bytes" ]; then
    curl -fsSL --retry 5 --retry-connrefused -C - -o "$piece.arriving" "@url@/merkavah-$hash.tar.zst" &
    curl=$!
    trap 'kill $curl 2> /dev/null || true' EXIT
    while kill -0 $curl 2> /dev/null; do
      echo "$(arrived) $bytes"
      sleep 0.2
    done
    status=0
    wait $curl || status=$?
    trap - EXIT
    # the server can't go on from there
    [ $status != 33 ] || { rm "$piece.arriving"; exec "$0" "$1"; }
    [ $status = 0 ] || exit $status
  fi
  [ "$(sha256sum < "$piece.arriving" | cut -d' ' -f1)" = "$hash" ] || { rm "$piece.arriving"; echo 'The download was damaged.' >&2; exit 1; }
  "$here/programs/unzstd" -c < "$piece.arriving" | tar xf - -C "$here"
  # a program names its interpreter, the C library's, by its whole path
  while read -r offset file; do
    printf %s "$here/lib/ld-linux-x86-64.so.2" | dd of="$here/$file" bs=4000 seek="$offset" oflag=seek_bytes conv=notrunc status=none
  done < "$piece.interpreters"
  rm "$piece.arriving"
  touch "$piece"
fi

if [ "$1" = rest ]; then
  before=$(readlink "$program/current" || true)
  ln -sfn "$version" "$program/.current"
  mv -T "$program/.current" "$program/current"
  for old in "$program"/*; do
    # an older one may still run, or be what the agents were last compiled with
    case "${old##*/}" in current | "$version" | "$before") continue ;; esac
    cat /proc/[0-9]*/maps "${XDG_CACHE_HOME:-$HOME/.cache}/merkavah/agents" 2> /dev/null | grep -qaF "/${old##*/}/" || rm -rf "$old"
  done
fi
