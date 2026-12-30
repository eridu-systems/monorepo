# An overlay with which only the used parts of nixpkgs' hackage-packages.nix are read: parsing its 17 MB takes an evaluation 90 MB for each nixpkgs, and ShellCheck alone needs it. The packages are the same.
final: _:
let
  # a file for each four letters that names begin with, and one that inherits every name from its file
  pieces = final.buildPackages.runCommandLocal "hackage-in-pieces" { } ''
    mkdir $out
    awk -v out=$out '
      function close_piece() { if (piece != "") close(file) }
      /^  [a-zA-Z0-9_"][^ ]* =( |$)/ {
        name = $1
        bare = tolower(name)
        gsub(/[^a-z0-9]/, "", bare)
        if (substr(bare, 1, 4) != piece) {
          close_piece()
          piece = substr(bare, 1, 4)
          file = out "/" piece ".nix"
          if (!(piece in names)) print "{ pkgs, lib, callPackage }: self: {" > file
        }
        names[piece] = names[piece] " " name
        inside = 1
      }
      /^}/ { inside = 0 }
      inside { print >> file }
      END {
        close_piece()
        print "args: self: {" > (out "/default.nix")
        for (piece in names) {
          print "}" >> (out "/" piece ".nix")
          close(out "/" piece ".nix")
          print "inherit (import ./" piece ".nix args self)" names[piece] ";" > (out "/default.nix")
        }
        print "}" > (out "/default.nix")
      }
    ' ${final.path}/pkgs/development/haskell-modules/hackage-packages.nix
  '';
in
{
  # an argument of haskell-modules/default.nix, which callPackage finds here
  initialPackages = import pieces;
}
