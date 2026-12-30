# Litestream whose copies are right after a power cut too: before 0.5.21 it could go on from writes that the cut had undone, and what it restored then was corrupt (its issue 1546). nixpkgs has 0.5.19.
{ litestream, fetchFromGitHub }:
litestream.overrideAttrs (
  final: _: {
    version = "0.5.21";
    src = fetchFromGitHub {
      owner = "benbjohnson";
      repo = "litestream";
      tag = "v${final.version}";
      hash = "sha256-zOTgqUa1+2SG2IlkPe/ujx3RZxfZ/LTqSyWT6pAci5U=";
    };
    vendorHash = "sha256-DwOwa/dbkiVgZ7kaHbLpAyHMmnjeCIpIAzYGV4z1DWY=";
  }
)
