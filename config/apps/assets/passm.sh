#!/usr/bin/env bash
# passm, the password store: passwords encrypted with age.

set -o pipefail
umask 077

action="$1"

[ -e usernames.json ] || {
    echo "{}" > usernames.json &&
    chmod 600 usernames.json
}
[ -e passm-ident.age ] || {
    echo "initializing password store, enter master password when prompted"
    if age-keygen -pq | age -p -a -o passm-ident.age; then
        chmod 600 passm-ident.age
    else
        rm -f passm-ident.age
    fi
}

# any client can read the clipboard under niri, so don't leave it there
copy() {
    printf %s "$1" | wl-copy
    (
        # survive the terminal closing before the timer runs out
        trap '' HUP
        sleep 30
        # unless something else has been copied since
        [ "$(wl-paste --no-newline 2>/dev/null)" = "$1" ] && wl-copy --clear
    ) </dev/null >/dev/null 2>&1 &
}

add_action() {
    file="$1"
    username="$2"
    password="$3"

    # autogenerate a password when prompt is left empty
    if [ -z "$password" ]; then
        password="$(head --bytes 48 /dev/urandom | basenc --base64 -w 0)"
        printf "\033[1A%s password: (generated, copied)\n" "$file";
        copy "$password"
    fi

    mkdir -p "$(dirname "$file")" &&
    age -e -a -i passm-ident.age -o "$file" <(echo "$password") &&
    jq --arg f "$file" --arg u "$username" '.[$f] = $u' usernames.json > usernames.json.tmp &&
    mv usernames.json.tmp usernames.json
    chmod 600 "$file"
}
get_action() {
    file="$1"

    username="$(jq --raw-output --arg f "$file" '.[$f]' usernames.json)"
    echo "username: $username"

    password="$(age -d -i passm-ident.age "$file")" || return

    echo "password: (copied)"
    copy "$password"
}
rm_action() {
    file="$1"

    rm "$file" &&
    jq --arg f "$file" 'del(.[$f])' usernames.json > usernames.json.tmp &&
    mv usernames.json.tmp usernames.json
}

case "$action" in
    # write encrypted password to $file and add username to usernames.json
    "add")
        echo -n "$2 username: "
        read -r username
        echo -n "$2 password: "
        read -r -s password
        echo
        add_action "$2" "$username" "$password";;

    # decrypt $file, copy password to clipboard, and get username
    "get")
        get_action "$2";;

    # remove $file and its corresponding entry in usernames.json
    "rm")
        rm_action "$2";;
esac
