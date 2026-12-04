{ mkDerivation, base, bytestring, criterion, deepseq, genvalidity
, genvalidity-criterion, hspec, lib, QuickCheck, splitmix
, validity-bytestring
}:
mkDerivation {
  pname = "genvalidity-bytestring";
  version = "1.0.0.2";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring genvalidity QuickCheck splitmix validity-bytestring
  ];
  testHaskellDepends = [
    base bytestring deepseq genvalidity hspec QuickCheck
  ];
  benchmarkHaskellDepends = [
    base bytestring criterion genvalidity-criterion
  ];
  homepage = "https://github.com/NorfairKing/validity#readme";
  description = "GenValidity support for ByteString";
  license = lib.licenses.mit;
}
