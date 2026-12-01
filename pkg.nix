{ mkDerivation, base, lib, QuickCheck, time, transformers, vector
}:
mkDerivation {
  pname = "dynamecs";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [ base transformers vector ];
  testHaskellDepends = [ base QuickCheck vector ];
  benchmarkHaskellDepends = [ base time transformers vector ];
  description = "A fast, generic entity-component-system for GHC >= 9.14";
  license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
}
