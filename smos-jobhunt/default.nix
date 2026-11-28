{ mkDerivation, aeson, autoexporter, base, containers, HaskellNet
, HaskellNet-SSL, lib, megaparsec, mime-mail, monad-logger, network
, opt-env-conf, opt-env-conf-test, password, path, path-io
, safe-coloured-text, safe-coloured-text-terminfo, smos-cli
, smos-data, smos-data-gen, smos-directory, smos-report, stache
, sydtest, sydtest-discover, text, time, unliftio
}:
mkDerivation {
  pname = "smos-jobhunt";
  version = "0.2.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson base containers HaskellNet HaskellNet-SSL megaparsec
    mime-mail monad-logger network opt-env-conf password path path-io
    safe-coloured-text safe-coloured-text-terminfo smos-cli smos-data
    smos-directory smos-report stache text time unliftio
  ];
  libraryToolDepends = [ autoexporter ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    base monad-logger opt-env-conf-test path path-io smos-data
    smos-data-gen sydtest time
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "smos-jobhunt";
}
