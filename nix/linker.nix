# The C compiler command of the GHC of ./interpreter.nix: gcc's driver with an assembler and a linker, which is all that Haskell code needs of it.
# The compilers of C and C++, nearly all of gcc's size, are left out, so C code and the C preprocessor don't work.
{
  runCommand,
  runtimeShell,
  removeReferencesTo,
  callPackage,
  stdenv,
}:
let
  gcc = stdenv.cc.cc;
  binutils = stdenv.cc.bintools.bintools;
  libraries = [
    "${stdenv.cc.libc}/lib/"
    "${gcc.lib}/lib/"
  ];
in
runCommand "linker" { nativeBuildInputs = [ removeReferencesTo ]; } ''
  mkdir $out
  cd ${gcc}
  cp --parents --no-preserve=mode bin/gcc libexec/gcc/*/*/collect2 lib/gcc/*/*/{crt*.o,libgcc.a,libgcc_eh.a} $out
  chmod +x $out/bin/gcc $out/libexec/gcc/*/*/collect2
  cp ${binutils}/bin/as $out/libexec/gcc/*/*/
  ln -s ${callPackage ./mold-x86-64.nix { }}/bin/ld.mold $out/libexec/gcc/*/*/
  find $out -type f -exec remove-references-to -t ${gcc} -t ${binutils} -t ${stdenv.cc.libc.dev} {} +
  cat > $out/bin/cc <<EOF
  #!${runtimeShell}
  exec $out/bin/gcc -fno-use-linker-plugin ${
    toString (map (directory: "-B${directory} -L${directory}") libraries)
  } "\$@" -fuse-ld=mold
  EOF
  chmod +x $out/bin/cc
''
