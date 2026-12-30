# A generation (`Replumb.Generation`) of an RC module, built by a host's builder. The builder is a command that makes one in the directory
# `build RC OUTPUT` names, as the built-in builder of the host's executable does. The layout is the same as the built-in
# builder's, so a host loads either alike.
{ runCommand }:
{
  build,
  rc,
  name ? "generation",
}:
runCommand name { } ''
  export HOME=$TMPDIR
  ${build} ${rc} "$out"
''
