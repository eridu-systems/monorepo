# eridu-deploy-run REV [BASE]: deploys REV over the revision this machine, $MACHINE, runs, which has to be BASE if that is given, if every gate holds; run as root in the
# unit eridu-deploy (by hand) or eridu-deploy@REV (by the merge runner). Its last line says how it ended, and it exits with 1 for a refusal, 4 if that is for what the commit is, 3 if the machine went back,
# and 5 if a switch would disturb the session of $SESSION_USER, for whose sake the commit is only the next boot's: the line is then the reasons, with "; " between them.
rev=$1
refused() {
  echo "$1"
  exit "${2:-1}"
}
[[ $rev =~ ^[0-9a-f]{40}$ ]] || refused "$rev isn't a full commit hash"

exec {lock}> /run/eridu-deploy.lock
flock --nonblock "$lock" || refused "another deploy is running"

deployed=$(/run/current-system/sw/bin/nixos-version --configuration-revision 2>/dev/null || true)
base=${2:-$deployed}
[[ $deployed = "$base" && $deployed =~ ^[0-9a-f]{40}$ ]] || refused "$MACHINE runs ${deployed:-a revision it does not record}${2:+, not $2}"
if [ "$rev" = "$deployed" ]; then
  echo "$MACHINE runs $rev already"
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export HOME=$work GIT_CONFIG_NOSYSTEM=1
git init --quiet --bare "$work/git"
git -C "$work/git" fetch --quiet "$REPOSITORY" main
git -C "$work/git" merge-base --is-ancestor "$rev" FETCH_HEAD || refused "$rev isn't on main"
git -C "$work/git" merge-base --is-ancestor "$base" "$rev" || refused "$base isn't an ancestor of $rev: deploying it would undo what $MACHINE runs"

builder() {
  if [ -n "$BUILDER_KEY" ]; then
    ssh -o BatchMode=yes -o IdentitiesOnly=yes -o ConnectTimeout=10 -o ServerAliveInterval=15 -i "$BUILDER_KEY" "$BUILDER" "$1"
  else
    runuser -u "${BUILDER%@*}" -- "$BASH" -c "$1"
  fi
}
builder true || refused "$BUILDER can't be reached"

echo "building $rev on $BUILDER"
flake="git+$REPOSITORY?ref=main&rev=$rev"
toplevel() { echo "'$flake#ours.nixosConfigurations.$1.config.system.build.toplevel'"; }
# That of $FIRST is built with it, as evaluating both takes little longer than one, and is then in nix's caches, for which the builder's user has no home. Another user may have made the directory.
system=$(builder "set -e
  export HOME=/var/tmp/deploy
  mkdir -p -m 700 \$HOME
  [ -O \$HOME ]
  ${FIRST:+nix build --quiet --no-link $(toplevel "$MACHINE") $(toplevel "$FIRST")}
  nix build --quiet --no-link --print-out-paths $(toplevel "$MACHINE")") || refused "$rev doesn't build" 4

# Runs systemctl for the manager of a user, root's being the system's.
manager() {
  local user=$1 uid
  shift
  if [ "$user" = root ]; then
    systemctl "$@"
  else
    uid=$(id -u "$user")
    as "$user" "XDG_RUNTIME_DIR=/run/user/$uid" systemctl --user "$@"
  fi
}
# Runs a command as the user, with this environment alone: NAME=VALUE… COMMAND…
as() {
  local user=$1
  shift
  runuser -u "$user" -- env -i PATH="$PATH" "$@"
}
# Runs systemctl for a unit, its last argument: USER/UNIT is one of that user's manager.
about() {
  local unit=${*: -1}
  case $unit in
    */*) manager "${unit%%/*}" "${@:1:$#-1}" "${unit#*/}" ;;
    *) systemctl "$@" ;;
  esac
}
# Notes in which run each of the units is, for `unsettled`.
declare -A run
watch() {
  local unit
  run=()
  for unit in "$@"; do run[$unit]=$(about show --property=InvocationID --value "$unit"); done
  watched=$SECONDS
}
# Prints which of the units haven't gone on since `watch`, for $SETTLING at least: one that keeps ending is up in between.
unsettled() {
  local unit left=$((watched + SETTLING - SECONDS))
  [ "$left" -le 0 ] || sleep "$left"
  for unit in "$@"; do
    # whoever logs out ends their units
    [[ $unit != "$SESSION_USER"/* || -d /run/user/$(id -u "$SESSION_USER") ]] || continue
    if [ "$(about show --property=InvocationID --value "$unit")" != "${run[$unit]}" ] || ! about is-active --quiet "$unit"; then echo "$unit"; fi
  done
}
# Prints the services that run and that a unit wants, but for a login's: of the system, of the session and of the users who have a manager without a login. The others come and go as they are asked for.
running() {
  local directory user prefix unit
  for directory in /root /var/lib/systemd/linger/* "/run/user/$(id -u "$SESSION_USER")"; do
    [ -e "$directory" ] || continue
    case $directory in
      /root) user=root prefix= ;;
      /run/*) user=$SESSION_USER prefix=$user/ ;;
      *) user=${directory##*/} prefix=$user/ ;;
    esac
    while read -r unit _; do
      if about show --property=WantedBy,RequiredBy --value "$prefix$unit" | tr ' ' '\n' | grep . | grep -qv '\.scope$'; then echo "$prefix$unit"; fi
    done < <(manager "$user" list-units --type=service --state=running --plain --no-legend --full)
  done
}
# while the system is copied and the agents are checked
read -r -a wanted <<< "$STAYING"
[ -z "$SESSION_USER" ] || mapfile -t wanted < <(running)
watch "${wanted[@]}"

# from the builder's cache (nixos/cache.nix), which must therefore run harmonia and sign with a key that this machine already trusts, and cache.nixos.org;
# rooted, as garbage may be collected before the switch
nix-store --realise "$system" --add-root "$work/system" > "$work/copied" || refused "$system can't be copied here"

if [ -n "$FIRST" ]; then
  echo "having $FIRST deploy $rev first"
  said=$(ssh -o BatchMode=yes -o IdentitiesOnly=yes -o ConnectTimeout=10 -o ServerAliveInterval=15 -i "$BUILDER_KEY" "deploy@$FIRST" "$rev") ||
    refused "$FIRST didn't deploy $rev, so $MACHINE stays on $base: ${said:-no answer}"
fi

# The agents compile their own programs as they start. The check puts the units of those whose program is another with the new library into the file, and the switch leaves them all alone. One whose program doesn't compile with the new library runs as it was built before, so it is told now, and nothing waits for it.
check=$system/etc/merkavah-v3/check
touch "$work/changed"
[ ! -x "$check" ] || "$check" "$rev" "$work/changed" || echo "the programs of the agents couldn't all be checked"

# One that is down or keeps ending already is no reason to go back.
staying=()
if [ ${#wanted[@]} != 0 ]; then
  restless=$(unsettled "${wanted[@]}")
  for unit in "${wanted[@]}"; do
    case $unit in
      */*) file=user/${unit#*/} ;;
      *) file=system/$unit ;;
    esac
    if [ -e "$system/etc/systemd/$file" ] && ! grep -qxF "$unit" <<< "$restless"; then staying+=("$unit"); fi
  done
fi

# Prints the units that a switch to the system stops or restarts in the manager of a user, with those that stop when these do.
stopping() {
  local user=$1 to=$2 said unit list
  local -a next
  local -A found=() active=()
  if [ "$user" = root ]; then
    said=$("$to/bin/switch-to-configuration" dry-activate 2>&1) || { echo "$said" >&2; return 1; }
  else
    # The dry run of the system leaves out the users' units, which a switch restarts too. This is how a switch calls itself for them.
    said=$(as "$user" "XDG_RUNTIME_DIR=/run/user/$(id -u "$user")" NIXOS_ACTION=dry-activate OLD_TOPLEVEL="$(readlink -f /run/current-system)" \
      __NIXOS_SWITCH_TO_CONFIGURATION_PARENT_EXE="$(readlink -f "$to/bin/.switch-to-configuration-wrapped")" \
      "$to/bin/switch-to-configuration" 2>&1) || { echo "$said" >&2; return 1; }
  fi
  echo "$said" >&2
  list=$(manager "$user" list-units --all --state=active,activating,reloading --plain --no-legend --full) || return 1
  while read -r unit _; do active[$unit]=yes; done <<< "$list"
  mapfile -t next < <(sed -nE 's/^would (stop|restart) the following (user )?units: //p' <<< "$said" | sed 's/, /\n/g')
  while [ ${#next[@]} != 0 ]; do
    unit=${next[0]}
    next=("${next[@]:1}")
    [ -z "${found[$unit]-}" ] || continue
    found[$unit]=yes
    echo "$unit"
    while read -r unit; do
      [ -z "${active[$unit]-}" ] || next+=("$unit")
    done < <(manager "$user" show --property=RequiredBy,RequisiteOf,BoundBy,ConsistsOf,PropagatesStopTo --value "$unit" | tr ' ' '\n' | grep .)
  done
}
# Prints how a switch to the system would disturb the session, a reason a line.
disturbances() {
  local to=$1 units unit pattern
  local -a patterns
  read -r -a patterns <<< "$SESSION_UNITS"
  # a dry run skips what NixOS checks before a switch
  "$to/bin/switch-to-configuration" check >&2 || echo "NixOS wants a boot rather than a switch"
  if units=$(stopping root "$to"); then
    while read -r unit; do
      for pattern in "${patterns[@]}"; do
        # shellcheck disable=SC2053
        if [[ $unit == $pattern ]]; then echo "$unit would stop or restart"; break; fi
      done
    done <<< "$units"
  else
    echo "a dry run of the switch fails"
  fi
  [ -d "/run/user/$(id -u "$SESSION_USER")" ] || return 0
  if units=$(stopping "$SESSION_USER" "$to"); then
    [ -z "$units" ] || while read -r unit; do echo "$unit of the session would stop or restart"; done <<< "$units"
  else
    echo "a dry run of the switch of the session's units fails"
  fi
}
# Prints which drivers of the system aren't those that the machine booted with, a reason a line.
other_drivers() {
  local to=$1 part
  for part in kernel initrd kernel-modules; do
    [ "$(readlink -f "$to/$part")" = "$(readlink -f "/run/booted-system/$part")" ] || echo "$part isn't the booted one"
  done
  [ "$(graphics "$to")" = "$(graphics /run/booted-system)" ] || echo "the graphics drivers aren't the booted ones"
}
graphics() {
  sed -n '/opengl-driver/p' "$1"/etc/tmpfiles.d/*.conf
}

profile=/nix/var/nix/profiles/system
before=$(readlink "$profile" || true)
# Takes the generation of this deploy away again: Lanzaboote boots the newest that there is, whichever the profile is at.
withdraw() {
  local made
  made=$(readlink "$profile")
  [ "$made" != "$before" ] || return 0
  nix-env --profile "$profile" --switch-generation "${before//[!0-9]/}"
  nix-env --profile "$profile" --delete-generations "${made//[!0-9]/}"
}

if [ -n "$SESSION_USER" ]; then
  reasons=$(other_drivers "$system"; disturbances "$system")
  if [ -n "$reasons" ]; then
    echo "making $system the next boot's"
    nix-env --profile "$profile" --set "$system"
    if ! "$system/bin/switch-to-configuration" boot; then
      withdraw
      "$profile/bin/switch-to-configuration" boot || true
      refused "it can't be made the next boot's"
    fi
    paste -sd';' <<< "$reasons" | sed 's/;/; /g'
    exit 5
  fi
fi

echo "switching to $system"
ran=$(readlink -f /run/current-system)
nix-env --profile "$profile" --set "$system"
switched=yes
"$system/bin/switch-to-configuration" switch || switched=no
mapfile -t changed < "$work/changed"
restart_changed() {
  [ "$switched" = yes ] && [ ${#changed[@]} != 0 ] || return 0
  systemctl try-restart "${changed[@]}" || true
}
restart_changed
# Prints which of the units aren't up.
down() {
  local unit
  for unit in "$@"; do systemctl is-active --quiet "$unit" || echo "$unit"; done
}
read -r -a required <<< "$HEALTHY"
for _ in $(seq 24); do
  failing=$(down "${required[@]}")
  [ -n "$failing" ] || break
  sleep 5
done
# an agent may end once, as it then goes back to the program that it was
if [ "$switched" = yes ] && [ -z "$failing" ] && [ ${#staying[@]} != 0 ]; then
  for _ in $(seq 5); do
    watch "${staying[@]}"
    failing=$(unsettled "${staying[@]}")
    [ -n "$failing" ] || break
  done
fi
if [ "$switched" = yes ] && [ -z "$failing" ]; then
  echo "$MACHINE runs $rev"
  exit 0
fi
why="the health check failed of: $(paste -sd' ' <<< "$failing")"
[ "$switched" = yes ] || why="the switch failed"
failed=$(systemctl --failed --no-legend --plain | cut -d' ' -f1 | paste -sd' ' || true)
echo "$why, so $MACHINE goes back to $base"
if [ -z "$SESSION_USER" ]; then
  nix-env --profile "$profile" --rollback
  "$profile/bin/switch-to-configuration" switch || true
  restart_changed
else
  # What ran may not be the generation before, which can be one that waits for a boot
  withdraw
  "$profile/bin/switch-to-configuration" boot || true
  # The units' old files may let a switch restart what the new ones don't
  reasons=$(disturbances "$ran")
  if [ -z "$reasons" ]; then
    "$ran/bin/switch-to-configuration" test || true
  else
    why+=", and it stays so until a boot, as going back would disturb the session: $(paste -sd, <<< "$reasons")"
  fi
fi
echo "$why${failed:+ (failed units: $failed)}"
exit 3
