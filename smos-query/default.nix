{ mkDerivation, aeson, aeson-pretty, autoexporter, base, bytestring
, conduit, containers, genvalidity-sydtest, IntervalMap, lib
, megaparsec, mtl, opt-env-conf, opt-env-conf-test, path, path-io
, pretty-relative-time, safe-coloured-text
, safe-coloured-text-terminfo, smos-cli, smos-data, smos-directory
, smos-directory-gen, smos-report, sydtest, sydtest-discover, text
, time, tz, validity-path, yaml
}:
mkDerivation {
  pname = "smos-query";
  version = "0.12.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-pretty base bytestring conduit containers IntervalMap
    megaparsec mtl opt-env-conf path pretty-relative-time
    safe-coloured-text safe-coloured-text-terminfo smos-cli smos-data
    smos-directory smos-report text time tz validity-path yaml
  ];
  libraryToolDepends = [ autoexporter ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    base genvalidity-sydtest opt-env-conf-test path path-io
    smos-directory-gen sydtest
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "smos-query";
}
