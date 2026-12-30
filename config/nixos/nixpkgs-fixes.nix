# Packages that don't build in nixpkgs of 2026-12-26. Each goes once the channel builds it by itself.
_: prev: {
  pythonPackagesExtensions = prev.pythonPackagesExtensions ++ [
    (_: python: {
      # the test's OTP secret is shorter than the 80 bits that pyotp now asks for
      pykeepass = python.pykeepass.overridePythonAttrs {
        postPatch = ''
          substituteInPlace tests/tests.py \
            --replace-fail "def test_find_entries_by_otp" "def skipped_find_entries_by_otp"
        '';
      };
    })
  ];
}
