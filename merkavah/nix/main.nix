# ./main.c as an object, for the programs that a GHC of ../../nix/interpreter.nix links, whose C compiler only links.
{ runCommandCC }:
ghc:
runCommandCC "merkavah-main.o" {
  nativeBuildInputs = [ ghc ];
} "cp ${./main.c} main.c; ghc -c -threaded -dynamic main.c -o $out"
