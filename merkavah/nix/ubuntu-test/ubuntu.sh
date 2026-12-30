#!/bin/bash
# Run by cloud-init, as root, in a VM of ../ubuntu-test.nix, which has nothing of Nix.
# once its getty starts, what this writes there may no longer come out
systemctl mask --now serial-getty@ttyS0.service
exec > /dev/ttyS0 2>&1
trap 'echo "it ended with $?"; journalctl --no-pager -n 60 _UID="$(id -u "$name")"; sync; poweroff -f' EXIT
set -ex -o pipefail

test ! -e /nix
curl -fsS -o /dialogue.py @host@/dialogue.py

# person NAME HOME: has as and home speak of them
person() {
  name=$1 home=$2
  echo 'where the treasure is' > "$home/secret"
}
# as in a terminal of WSL, which has no session: as [VARIABLE=VALUE]... COMMAND...
as() { setpriv --reuid "$name" --regid "$name" --init-groups env -i -C "$home" HOME="$home" USER="$name" LANG=C.UTF-8 PATH="$home/.local/bin:/usr/bin:/bin" "$@"; }
saw() { grep -F -- "$1" /seen; }
versions() { find "$home/.local/share/merkavah/program" -mindepth 1 -maxdepth 1 -type d | wc -l; }
# what they wrote is theirs, wherever it is, but for the empty directories that GHC leaves
wroteOnlyHome() { test -z "$(find / -xdev -user "$name" -not -path "$(readlink -f "$home")*" -not -path '/proc/*' -not \( -path '/tmp/ghc*_tmp_*' -empty \) | tee /dev/stderr)"; }
nothingRuns() { for _ in $(seq 60); do pgrep -u "$name" -l 'agents|merkavah' || return 0; sleep 1; done; return 1; }
other=('Numbers' 4 'Where is it?' http://10.0.2.2:8518/v1 'Which model of theirs?' repeater 'Your key')

useradd --create-home --shell /bin/bash ada
person ada /home/ada
echo "== one command, in a locale that this system hasn't got"
as LC_ALL=pt_BR.UTF-8 python3 /dialogue.py 'curl -fsSL @host@/install | sh' "${other[@]}" wrong 'Your key' the-key 'Say what you want done' 'Slowly now.' 'I heard this' | tee /seen
saw "The key isn't accepted: No such key."
saw 'thinking, 2 s'
nothingRuns

echo "== it works where they are, has git, compiles its own program, and shows its code when asked"
as mkdir work
as python3 /dialogue.py 'cd work; merkavah' '> ' 'look: [sh|pwd; git -C ~/.config/merkavah log --oneline | cat; merkavah check|]' 'It compiles.' /code 'log --oneline' | tee /seen
saw /home/ada/work
saw 'As merkavah init made it'
wroteOnlyHome

echo "== it reads a PDF"
cat > /home/ada/work/barley.pdf <<'PDF'
%PDF-1.4
1 0 obj <</Type /Catalog /Pages 2 0 R>> endobj
2 0 obj <</Type /Pages /Kids [3 0 R] /Count 1>> endobj
3 0 obj <</Type /Page /Parent 2 0 R /MediaBox [0 0 300 200] /Contents 4 0 R /Resources <</Font <</F1 <</Type /Font /Subtype /Type1 /BaseFont /Helvetica>>>>>>>> endobj
4 0 obj <</Length 58>> stream
BT /F1 12 Tf 40 150 Td (Nine sacks of barley came.) Tj ET
endstream endobj
trailer <</Root 1 0 R>>
PDF
as python3 /dialogue.py 'cd work; merkavah' '> ' 'look: view "barley.pdf"' 'Nine sacks of barley came.' | tee /seen

echo "== an agent that dies says so, and is there again once somebody speaks"
as python3 /dialogue.py merkavah '> ' 'look: [sh|pkill -KILL -x agents|]' 'killed by signal 9' 'Are you there?' 'I heard this' 'Still there?' '- Still there?' | tee /seen
saw 'Merkavah: I heard this'
nothingRuns

echo "== where a Haskell project is, with what stack and cabal say of its packages, it compiles and runs with its own"
as mkdir project
echo clear-package-db | tee "/home/ada/project/.ghc.environment.x86_64-linux-$(as sh -c '.local/share/merkavah/program/current/ghc/bin/ghc --numeric-version')"
as rm -r .cache/merkavah/agents .cache/merkavah/objects
as GHC_PACKAGE_PATH=/nowhere GHC_ENVIRONMENT=/nowhere GHCRTS=-N2 LIBRARY_PATH=/nowhere COMPILER_PATH=/nowhere GCC_EXEC_PREFIX=/nowhere/ \
  python3 /dialogue.py 'cd project; merkavah' '> ' 'look: [sh|merkavah check; echo $((6 * 7)) sacks|]' '42 sacks' | tee /seen
saw 'It compiles.'

echo "== an update while an agent runs: that goes on in its version, and the one before stays until the next"
test "$(versions)" = 1
first=$(readlink /home/ada/.local/share/merkavah/program/current)
as python3 /dialogue.py merkavah '> ' 'Before.' 'I heard this' '' 'Never comes.' > /running 2>&1 &
until grep -qF "/$first/" "/proc/$(pgrep -u ada -o agents)/maps"; do sleep 1; done
as python3 /dialogue.py 'curl -fsSL @host@/later/install | sh' 'is the one in use now.' | tee /seen
second=$(readlink /home/ada/.local/share/merkavah/program/current)
test "$first" != "$second"
test "$(versions)" = 2
as python3 /dialogue.py merkavah '> ' 'look: [sh|echo $((6 * 7))|]' '42' | tee /seen
pgrep -u ada -f 'dialogue.py merkavah . .*Before'
pkill -u ada -f dialogue.py
nothingRuns

echo "== a download that stops goes on from there"
useradd --create-home --shell /bin/bash eve
person eve /home/eve
as setsid -w sh -c 'curl -fsSL @host@/install | sh' < /dev/null || true
as timeout 0.4 /home/eve/.local/share/merkavah/program/current/programs/fetch rest || true
test -s /home/eve/.local/share/merkavah/program/current/pieces/rest.arriving
as python3 /dialogue.py 'curl -fsSL @host@/install | sh' "${other[@]}" the-key 'Say what you want done' 'Good evening.' 'I heard this' | tee /seen

echo "== a home with a space in its path, and one that is a link"
useradd --create-home --home-dir '/home/bea and cy' --shell /bin/bash bea
useradd --create-home --home-dir /srv/dan --shell /bin/bash dan
ln -s /srv/dan /home/dan
usermod --home /home/dan dan
for who in bea dan; do
  person "$who" "$(getent passwd "$who" | cut -d: -f6)"
  as python3 /dialogue.py 'curl -fsSL @host@/install | sh' "${other[@]}" the-key 'Say what you want done' 'look: [sh|git -C ~/.config/merkavah log --oneline | cat; merkavah check|]' 'It compiles.' | tee /seen
  wroteOnlyHome
done

test ! -e /nix
trap - EXIT
echo "ALL IS WELL"
sync
poweroff -f
