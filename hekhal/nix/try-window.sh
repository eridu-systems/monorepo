#!/usr/bin/env bash
# Opens hk with a page to try it with, asks three questions, and prints a short report to paste.
errors=$(mktemp)
trap 'rm -f "$errors"' EXIT

echo "A window opens. Do what it says, and close it."
drawn=$(@hk@ --try-window 2> "$errors")
status=$?

if [ $status = 0 ]; then
  read -rp "Is the text sharp? " sharp
  read -rp "Did copying work, from the window and into it? " copying
  read -rp "Did it feel slow to type or to scroll? " slow
  answers="sharp: $sharp
copying: $copying
slow: $slow"
else
  read -rp "It ended with an error. What did you see? " seen
  answers="ended with $status: $seen"
fi

echo
echo "The report, to paste to whoever asked you to try it:"
echo
echo '```'
echo "$(. /etc/os-release && echo "$PRETTY_NAME"), Linux $(uname -r), $(nproc) cores, ${XDG_CURRENT_DESKTOP:-no name for the desktop}"
[ ! -e /mnt/wslg/versions.txt ] || head -n 1 /mnt/wslg/versions.txt
[ -z "$drawn" ] || echo "$drawn"
echo "$answers"
tail -n 5 "$errors"
echo '```'
