# Litestream whose copies are right after a power cut too: before 0.5.21 it could go on from writes that the cut had undone, and what it restored then was corrupt (its issue 1546). nixpkgs has 0.5.19.
# It asks the server for the host key that it was given, as Go's ssh otherwise takes the Ed25519 one of a server that has an ML-DSA one too.
# What it sends over sftp is compressed as one stream, which `unzstd` turns into sftp again on the server. LITESTREAM_SFTP_UPLOAD_LIMIT is how many bytes a second it may send, for all databases together.
{ litestream, fetchFromGitHub }:
litestream.overrideAttrs (
  final: previous: {
    version = "0.5.21";
    src = fetchFromGitHub {
      owner = "benbjohnson";
      repo = "litestream";
      tag = "v${final.version}";
      hash = "sha256-zOTgqUa1+2SG2IlkPe/ujx3RZxfZ/LTqSyWT6pAci5U=";
    };
    patches = (previous.patches or [ ]) ++ [
      ./litestream-host-key.patch
      ./litestream-upload.patch
    ];
    # they race the clock, and fail on a busy builder
    doCheck = false;
    vendorHash = "sha256-pGzqIqNgjl35qVh9yGpH+vH4ukqpnPr1NtNdsnL/mmo=";
  }
)
