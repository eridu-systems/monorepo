# ci-status [REPO [COMMIT]]: what CI runs and its newest results, or one commit's, with the checks that failed and the end of its log, from what CI publishes (default.nix), so on any machine.
{
  writeShellApplication,
  coreutils,
  curl,
  gawk,
}:
writeShellApplication {
  name = "ci-status";
  runtimeInputs = [
    coreutils
    curl
    gawk
  ];
  text = ''
    url=https://private.git.eridu.systems/ci
    index=$(curl --silent --show-error --fail --max-time 30 "$url/index.txt")
    show() {
      while read -r finished result level seconds name sha ref failed; do
        printf '%s  %-4s %-4s %5ss  %s %s %s%s\n' "$(date -d "@$finished" '+%F %H:%M %Z')" "$result" "$level" "$seconds" "$name" "''${sha:0:10}" "$ref" "''${failed:+ failed: $failed}"
      done
    }
    found=$(awk -v name="''${1:-}" -v commit="''${2:-}" '(name == "" || $5 == name) && index($6, commit) == 1' <<<"$index")
    [ -n "$found" ] || { echo "CI has no such result among its newest 200" >&2; exit 1; }
    if [ $# -lt 2 ]; then
      read -r since state level name sha ref < <(curl --silent --fail --max-time 30 "$url/.run") || true
      [ "$state" != running ] || printf '%s  running %-4s     %s %s %s\n' "$(date -d "@$since" '+%F %H:%M %Z')" "$level" "$name" "''${sha:0:10}" "$ref"
      awk 'NR <= 20' <<<"$found" | show
    else
      awk 'NR == 1' <<<"$found" | show
      log=$(curl --silent --show-error --fail --max-time 60 "$url/$(awk 'NR == 1 { print $5 "/" $6 ".log" }' <<<"$found")" | tr -d '\0')
      awk '/^What failed, and why:/ { found = 1 } found' <<<"$log" | grep . || tail -n 40 <<<"$log"
    fi
  '';
}
