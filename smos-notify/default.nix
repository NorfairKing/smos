{ mkDerivation, base, conduit, containers, hashable, lib
, monad-logger, opt-env-conf, opt-env-conf-test, path, path-io
, persistent, persistent-sqlite, pretty-relative-time, pretty-show
, process, smos-cli, smos-data, smos-directory, sydtest
, sydtest-discover, text, time
}:
mkDerivation {
  pname = "smos-notify";
  version = "0.6.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  enableSeparateDataOutput = true;
  libraryHaskellDepends = [
    base conduit containers hashable monad-logger opt-env-conf path
    path-io persistent persistent-sqlite pretty-relative-time
    pretty-show process smos-cli smos-data smos-directory text time
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [ base opt-env-conf-test sydtest ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "smos-notify";
}
