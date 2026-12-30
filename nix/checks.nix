# The checks of the whole tree.
{ pkgs, self }:
{
  # the sizes of the skills, and a doc comment atop every source file
  texts = pkgs.runCommand "texts" { } ''
    ${pkgs.lib.getExe (import ./program.nix pkgs "texts-check" { main = ./texts-check.hs; })} ${self}
    touch $out
  '';

  # System.Random can be predicted. Only these files import it, for ids that grant nothing and for delays.
  predictable-randomness = pkgs.runCommand "predictable-randomness" { } ''
    cd ${self}
    grep -rlE --include='*.hs' --exclude-dir=test '^ *import .*System\.Random' . | sort > $TMPDIR/found
    sort > $TMPDIR/allowed <<'END'
    ./haskcord/src/Haskcord/Internal/Gateway.hs
    END
    if ! diff $TMPDIR/allowed $TMPDIR/found; then echo "predictable randomness: > is a new use, < is gone. For a secret use Crypto.Random.getRandomBytes, else update the list in nix/checks.nix" >&2; exit 1; fi
    touch $out
  '';
}
