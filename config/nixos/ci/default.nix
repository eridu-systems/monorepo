# The checks of each exported repo's main line, run on mattock (nixos/builder.nix), and on request (refs/ci/*) and nightly the flake's `slowChecks` too.
# A repo with refs/ci/live, the commit that runs (merge-runner), has only that and what else is requested checked.
#
# A repo's flake inputs must be fetchable by the user `ci` (public https, not ssh), and its checks need only features that
# mattock has. A test that needs nix itself can't run in a build sandbox.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  state = "/data/ci";
  maxAgeDays = 7;
  nightlyHour = "03";
  # the branch each repo's CI follows, where it isn't main
  mainLines = { };

  # The checks a log says failed: the flake's attributes, else the derivations that didn't build.
  failedChecks = pkgs.writeShellApplication {
    name = "ci-failed-checks";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.gnused
    ];
    text = ''
      log=$1
      attributes=$(grep -aoE "failed to (build|evaluate) attribute '[^']*'" "$log" | sed "s/.*attribute '//; s/'\$//; s/^[a-zA-Z]*\.[^.]*\.//" | sort -u | paste -sd' ' - || true)
      if [ -n "$attributes" ]; then echo "$attributes"; else
        grep -ao "Cannot build '[^']*'" "$log" | sed "s|.*/[a-z0-9]\{32\}-||; s/\.drv'\$//" | sort -u | paste -sd' ' - || true
      fi
    '';
  };

  ciStatus = pkgs.callPackage ./status.nix { };

  ci = pkgs.writeShellApplication {
    name = "ci";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.openssh
      pkgs.gnused
      failedChecks
    ];
    text = ''
      www=${state}/www
      export HOME=${state} GIT_AUTHOR_NAME=ci GIT_AUTHOR_EMAIL=ci@eridu.systems GIT_COMMITTER_NAME=ci GIT_COMMITTER_EMAIL=ci@eridu.systems

      escape() { sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g'; }

      # `level` is fast (`nix flake check`) or full, which builds the flake's `slowChecks` as well.
      # mattock evaluates and builds (eridu's memory can't, and ur's is the agents'), through `ci-check`, the forced command of
      # this user's key there. It returns 1 if mattock is unreachable (255), which leaves the commit unchecked.
      check() {
        local repo=$1 ref=$2 sha=$3 level=$4
        local name dir
        name=$(basename "$repo" .git) dir=$www/$name
        # eridu.foo until every builder runs a ci-check that takes eridu.systems
        local flake="git+https://private.git.eridu.systems/$name?ref=$ref&rev=$sha"
        mkdir -p "$dir"
        echo "$(date +%s) running $level $name $sha $ref" >"$www/.run"
        local start=$SECONDS
        local code=0
        ssh -n -i ${state}/ssh/id_mldsa44_ed25519 -i ${state}/ssh/id_ed25519 -o IdentitiesOnly=yes -o BatchMode=yes -o ConnectTimeout=20 \
          -o ServerAliveInterval=30 ci@mattock "$flake $level" >"$dir/$sha.log" 2>&1 || code=$?
        [ "$code" -ne 255 ] || return 1
        local result=pass
        [ "$code" -eq 0 ] || result=fail
        local failed=
        [ "$code" -eq 0 ] || failed=$(ci-failed-checks "$dir/$sha.log")
        git -C "$repo" notes --ref=ci add -f \
          -m "nix flake check ($level): $result''${failed:+, failed: $failed} (https://private.git.eridu.systems/ci/$name/$sha.log)" "$sha" || true
        echo "$result $(date +%s) $((SECONDS - start)) $ref $level" >"$dir/$sha.status"
      }

      # Whether the commit has a flake and isn't checked yet.
      wanted() {
        local repo=$1 sha=$2 level=$3
        local status
        status=$www/$(basename "$repo" .git)/$sha.status
        git -C "$repo" cat-file -e "$sha:flake.nix" 2>/dev/null || return 1
        [ ! -e "$status" ] || { [ "$level" = full ] && ! grep -q ' full$' "$status"; }
      }

      mainLine() {
        case "$1" in
          ${lib.concatStringsSep "
          " (
            lib.mapAttrsToList (name: branch: "${name}) echo ${branch} ;;") mainLines
          )}
          *) echo main ;;
        esac
      }

      # The checks that were asked for, as `repository ref commit level`.
      requested() {
        local repo ref sha
        for repo in "''${repositories[@]}"; do
          git -C "$repo" for-each-ref --format='%(refname) %(objectname)' refs/ci/ |
            while read -r ref sha; do
              if wanted "$repo" "$sha" full; then echo "$repo $ref $sha full"; fi
            done
        done
      }

      # The checks of the main lines' heads, and at night in full.
      unrequested() {
        local repo ref sha date level
        for level in fast ''${nightly:+full}; do
          for repo in "''${repositories[@]}"; do
            [ -z "$(git -C "$repo" for-each-ref refs/ci/live)" ] || continue
            ref=refs/heads/$(mainLine "$(basename "$repo" .git)")
            read -r sha date < <(git -C "$repo" for-each-ref --format='%(objectname) %(committerdate:unix)' "$ref") || continue
            [ $((now - date)) -lt $((${toString maxAgeDays} * 86400)) ] || continue
            [ "$level" = fast ] || [ $((now - date)) -lt 86400 ] || continue
            if wanted "$repo" "$sha" "$level"; then echo "$repo $ref $sha $level"; fi
          done
        done
      }

      page() {
        local status result finished seconds ref level sha name failed
        : >"$www/index.txt.new"
        {
          echo '<!doctype html><meta charset=utf-8><title>ci</title><link rel=stylesheet href=/cgit.css><link rel=icon href=https://eridu.systems/files/icon-light.png type=image/png media="(prefers-color-scheme: light)"><link rel=icon href=https://eridu.systems/files/icon-dark.png type=image/png media="(prefers-color-scheme: dark)"><pre>'
          # shellcheck disable=SC2012
          for status in $(ls -t "$www"/*/*.status | head -200); do
            read -r result finished seconds ref level <"$status"
            sha=$(basename "$status" .status)
            name=$(basename "$(dirname "$status")")
            printf '%s  %-4s %-4s %5ss  <a href="/%s/commit/?id=%s">%s</a>  %s  <a href="%s/%s.log">log</a>\n' \
              "$(date -u -d "@$finished" '+%F %H:%M')" "$result" "$level" "$seconds" \
              "$name" "$sha" "''${sha:0:10}" "$(echo "$name $ref" | escape)" "$name" "$sha"
            failed=
            [ "$result" = pass ] || failed=$(ci-failed-checks "''${status%.status}.log")
            echo "$finished $result $level $seconds $name $sha $ref $failed" >>"$www/index.txt.new"
          done
          echo '</pre>'
        } >"$www/index.html.new"
        mv "$www/index.html.new" "$www/index.html"
        mv "$www/index.txt.new" "$www/index.txt"
      }

      mkdir -p "$www" ${state}/ssh
      started=$(date +%s)
      trap 'echo "$started ended $(date +%s)" >"$www/.run"' EXIT
      for type in mldsa44-ed25519 ed25519; do
        key=${state}/ssh/id_''${type//-/_}
        [ -e "$key" ] || ssh-keygen -q -t "$type" -N "" -C ci@eridu -f "$key"
      done
      now=$(date +%s)
      nightly=
      repositories=()
      for repo in /data/git/*.git; do
        [ ! -e "$repo/git-daemon-export-ok" ] || repositories+=("$repo")
      done
      if [ "$(date +%H)" -ge ${nightlyHour} ] && [ ! -e "$www/.nightly-$(date +%F)" ]; then
        nightly=1
        touch "$www/.nightly-$(date +%F)"
      fi
      # one check at a time, and what comes next is looked up after each
      while next=$(requested; unrequested) && [ -n "$next" ]; do
        read -r repo ref sha level <<<"$next"
        check "$repo" "$ref" "$sha" "$level" || break
        page
      done
      page
    '';
  };
in
{
  users.groups.ci = { };
  users.users.ci = {
    isSystemUser = true;
    group = "ci";
    home = state;
    extraGroups = [ "git-writers" ];
  };
  environment.systemPackages = [ ciStatus ];
  systemd.tmpfiles.rules = [ "d ${state} 0755 ci ci -" ];

  systemd.services.ci = {
    # a deploy would wait for the run that it starts anew, for an hour; the timer's next one is soon enough
    restartIfChanged = false;
    serviceConfig = {
      Type = "oneshot";
      User = "ci";
      UMask = "0022";
      ExecStart = lib.getExe ci;
      TimeoutStartSec = "infinity";
    };
  };
  systemd.timers.ci = {
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnBootSec = "2min";
      OnUnitInactiveSec = "1min";
    };
  };

  services.nginx.virtualHosts."private.git.eridu.systems".locations."/ci/" = {
    alias = "${state}/www/";
    index = "index.html";
    extraConfig = "default_type text/plain;";
  };
}
