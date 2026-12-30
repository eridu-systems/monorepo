#!/bin/bash
# Run by cloud-init, as root, in a VM of ../ubuntu-test.nix: a desktop, on which one command does all else in a window.
# once its getty starts, what this writes there may no longer come out
systemctl mask --now serial-getty@ttyS0.service
exec > /dev/ttyS0 2>&1
trap 'echo "it ended with $?"; tar cf /dev/vdb -C /pictures .; sync; poweroff -f' EXIT
set -ex -o pipefail

useradd --create-home --shell /bin/bash ada
echo 'where the treasure is' > /home/ada/secret
mkdir -m 777 /pictures

# the desktop is of Nix's store, and nothing of merkavah may load anything there
curl -fsS @host@/desktop.tar | tar x -C /
(
  set +ex
  while sleep 0.5; do
    for process in $(pgrep -u ada 'merkavah|agents|replumb|ghc|gcc|collect2|mold'); do
      tr '\0' ' ' < "/proc/$process/cmdline" > /command && grep -H /nix/store "/proc/$process/maps" | sed "s|^|$(cat /command) |"
    done >> /strangers 2> /dev/null
    pgrep -u ada -l 'merkavah|agents|replumb|ghc|mold' >> /watched
  done
) &
curl -fsS -o /window.py @host@/window.py
loginctl enable-linger ada
systemctl start "user@$(id -u ada)"
test ! -e /run/opengl-driver

window() {
  setpriv --reuid ada --regid ada --init-groups env -i -C /home/ada HOME=/home/ada USER=ada LANG=C.UTF-8 PATH=/home/ada/.local/bin:@path@:/usr/bin:/bin:/usr/sbin:/sbin \
    hekhal-test-desktop python3 /window.py "$@"
}

# as the reader says that there is an empty text to edit, and the cursor is in it
writing="'' '' caret 0"

echo "== one command, and the window asks for the rest, with our drivers, as the system has none"
window /pictures/install 'curl -fsSL @host@/install | sh' 'Where do you want to get models from' '<Return><Down><Down><Down><Return>' '☑ Another' '<Down><Down><Return>' \
  'Where is it' 'http://10.0.2.2:8518/v1<Return>' 'Which model of theirs' 'repeater<Return>' 'Your key for repeater' 'paste:the-key' '•••••••' '<Return>' \
  'All is there' '<Return>' "$writing" 'Good evening.<Return>' 'I heard this' | tee /seen
grep 'Graphics drivers' /seen
test "$(grep -rl the-key /home/ada)" = /home/ada/.local/share/merkavah/api-key

echo "== another conversation"
window /pictures/again merkavah "$writing" 'look: [sh|cat ~/secret|]<Return>' 'treasure'

echo "== nothing of merkavah loaded anything of the store"
for program in merkavah-window agents replumb ghc; do grep -m1 "$program" /watched; done
if sort -u /strangers | grep .; then exit 1; fi

echo "ALL IS WELL"
