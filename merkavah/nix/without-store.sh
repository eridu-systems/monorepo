# Fails if anything in the directory names Nix's store, or is a link to outside of it: without-store.sh DIRECTORY
cd "$1" || exit 1
named=$(grep -rlaF /nix/store . || true)
outside=$(find . -type l -lname '/*'; find . -xtype l)
[ -z "$named$outside" ] || { printf 'These name the store:\n%s\nThese are links to nowhere, or to outside:\n%s\n' "$named" "$outside" >&2; exit 1; }
