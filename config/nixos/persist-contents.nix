# A path newly listed in `environment.persistence` keeps what it holds: impermanence would mount an empty directory over it, or refuse a file.
# The contents are there only until the next boot wipes `/`, so a new path has to be deployed with a switch. At a boot there is nothing to keep, and in the
# initrd a store may not be mounted yet.
{ config, lib, ... }:
let
  stores = lib.filter (store: store.enable) (lib.attrValues config.environment.persistence);
  lists = stores ++ lib.concatMap (store: lib.attrValues store.users) stores;
  persisted = map (entry: {
    store = entry.persistentStoragePath;
    path = entry.dirPath or entry.filePath;
  }) (lib.concatMap (list: list.directories ++ list.files) lists);
  # a directory comes before what is in it, which would otherwise make its place in the store
  parentsFirst = lib.sort (a: b: a.path < b.path) persisted;
in
{
  system.activationScripts = lib.mkIf (persisted != [ ]) {
    keepPersistedContents.text = ''
      # impermanence gives a parent's owner and mode in the store to the one outside it
      makeStoreParents() {
        local store=$1 path=$2
        [ ! -e "$store$path" ] || return 0
        if [ "$path" = / ]; then mkdir -p "$store"; return; fi
        makeStoreParents "$store" "$(dirname "$path")" &&
          mkdir "$store$path" &&
          chown --reference="$path" "$store$path" &&
          chmod --reference="$path" "$store$path"
      }

      keepContents() {
        local store=$1 path=$2 partial=$1$2.partial
        [ -z "''${IN_NIXOS_SYSTEMD_STAGE1:-}" ] && [ -e "$path" ] && [ ! -L "$path" ] && ! mountpoint -q "$path" || return 0
        # empty is what a failed copy leaves, as impermanence then makes the directory
        [ -z "$(ls -A "$store$path" 2>/dev/null)" ] || return 0
        makeStoreParents "$store" "$(dirname "$path")" &&
          rm -rf "$partial" &&
          cp -a --one-file-system "$path" "$partial" &&
          mv -T "$partial" "$store$path" || return
        # a directory can be mounted over, a file with contents can't
        [ -d "$path" ] || rm "$path"
      }

      ${lib.concatMapStringsSep "\n" (
        { store, path }:
        lib.escapeShellArgs [
          "keepContents"
          store
          path
        ]
      ) parentsFirst}
    '';
    createPersistentStorageDirs.deps = [ "keepPersistedContents" ];
  };
}
