# What a web server at `url` serves for `curl URL | sh`: the script (./install.sh) as `install`, the archive that it unpacks, with what the window needs, and the pieces that ./fetch.sh has come after that.
{
  pkgsStatic,
  runCommand,
  writeText,
  patchelf,
  pkgs,
  zstd,
}:
{
  package,
  # in their order, each with its name and the files that it is for
  pieces,
  url,
}:
let
  # few systems have it
  unzstd = pkgsStatic.zstd.overrideAttrs {
    pname = "unzstd";
    outputs = [ "out" ];
    dontUseCmakeConfigure = true;
    preConfigure = "";
    buildPhase = "make -C programs zstd-decompress";
    doCheck = false;
    installPhase = "install -D programs/zstd-decompress $out/bin/unzstd; $STRIP $out/bin/unzstd";
    preInstall = "";
    postInstall = "";
    postFixup = "";
  };
in
runCommand "${package.name}-site"
  {
    nativeBuildInputs = [
      patchelf
      (import ../../nix/program.nix pkgs "pieces" {
        main = ./pieces.hs;
        modules = [ ./Loading.hs ];
        libraries = p: [ p.aeson ];
      })
      zstd
    ];
  }
  ''
    mkdir -p $out new/pieces new/programs
    pieces ${writeText "pieces.json" (builtins.toJSON pieces)} ${package.plan} ${package} lists
    archive() { tar --create --owner=0 --group=0 --numeric-owner --mode=u+w --mtime=@1 "$@"; }
    for piece in rest drivers window; do
      archive --directory ${package} --files-from $PWD/lists/$piece.files --directory $PWD/lists pieces/$piece.interpreters | zstd -19 --long=27 -T0 -q -o $piece.tar.zst
      hash=$(sha256sum $piece.tar.zst | cut -d' ' -f1)
      echo "$hash $(stat -c %s $piece.tar.zst)" > new/pieces/$piece.wanted
      [ $piece = window ] || mv $piece.tar.zst $out/merkavah-$hash.tar.zst
    done
    # the window's is there already when its turn comes
    mv window.tar.zst new/pieces/window.arriving
    install -m755 ${unzstd}/bin/unzstd new/programs/unzstd
    substitute ${./fetch.sh} new/programs/fetch --subst-var-by url ${url}
    chmod +x new/programs/fetch
    archive --sort=name --file first --directory new .
    hash=$(sha256sum first | cut -d' ' -f1)
    version=$(echo $hash | cut -c1-12)
    mv first $out/merkavah-$version.tar
    substitute ${./install.sh} $out/install --subst-var-by url ${url} --subst-var version --subst-var hash
  ''
