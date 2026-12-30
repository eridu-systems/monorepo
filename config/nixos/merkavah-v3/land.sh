# land, in a worktree: brings its commits to eridu's main if they build, with the systems of the servers and the checks of what they change. Prints why if they don't. Markdown alone needs no build.
refused() {
  echo "Not landed: $1"
  exit 1
}
cd "$(git rev-parse --show-toplevel)"
[ -z "$(git status --porcelain)" ] || refused "there is something here that isn't committed"
onto_main() {
  git fetch --quiet origin main
  git rebase --quiet origin/main || {
    git rebase --abort
    refused "it conflicts with main, so rebase onto origin/main first"
  }
}
onto_main
[ "$(git diff origin/main HEAD | grep -cE '^\+(<<<<<<<|>>>>>>>) ')" = 0 ] || refused "it has a conflict's markers in it"
changed=$(git diff --name-only origin/main HEAD)
if [ -z "$changed" ]; then
  echo "main has all of it"
  exit 0
fi
# before the build, as the deploy would build anew what the merge runner formats. What can't be parsed stays as it is, for the build to judge
format origin/main || true
git diff --quiet || git commit --quiet --all --message format
if grep -qv '\.md$' <<< "$changed"; then
  # The checks of a directory in a project (replumb-core-*), if it has some, or else the project's. Those of config/ are VMs, which run on what is live.
  checks=$(CHANGED=$changed nix eval --impure --raw .#checks.x86_64-linux --apply '
    checks:
    let
      split = separator: text: builtins.filter builtins.isString (builtins.split separator text);
      startingWith = prefix: builtins.filter (name: builtins.substring 0 (builtins.stringLength prefix) name == prefix) (builtins.attrNames checks);
      checksOf =
        file:
        let
          path = split "/" file;
          inner = startingWith "${builtins.elemAt path 0}-${builtins.elemAt path 1}-";
        in
        if builtins.length path < 2 || builtins.head path == "config" then [ ] else if inner != [ ] then inner else startingWith "${builtins.head path}-";
    in
    toString (builtins.concatMap checksOf (split "\n" (builtins.getEnv "CHANGED")))
  ' | tr ' ' '\n' | sort -u)
  systems=(nixosConfigurations.{ur,eridu}.config.system.build.toplevel)
  echo "building ${systems[*]} $checks"
  build-turn
  evaluate() { nix path-info --quiet --derivation "$@"; }
  # At once, each in a process of its own. Only with its cache does Nix evaluate the flake once for all the checks, and one process alone can write that.
  derivations=$(
    evaluations=()
    for system in "${systems[@]}"; do
      evaluate --no-eval-cache ".#$system" &
      evaluations+=($!)
    done
    if [ -n "$checks" ]; then
      mapfile -t checks <<< "$checks"
      evaluate "${checks[@]/#/.#checks.x86_64-linux.}" &
      evaluations+=($!)
    fi
    for evaluation in "${evaluations[@]}"; do wait "$evaluation" || exit 1; done
  ) || refused "it doesn't evaluate"
  nix build --quiet --keep-going --no-link --stdin <<< "${derivations//$'\n'/^*$'\n'}^*" || refused "it doesn't build"
fi
for _ in 1 2 3 4 5; do
  if git push --quiet origin HEAD:refs/heads/main; then
    echo "$(git rev-parse --short HEAD) is on main"
    exit 0
  fi
  # somebody else landed meanwhile
  onto_main
done
refused "main can't be pushed to"
