{ mkDerivation, base, conduit, containers, genvalidity
, genvalidity-path, genvalidity-sydtest
, genvalidity-sydtest-hashable, hashable, lib, monad-logger
, opt-env-conf, opt-env-conf-test, path, path-io, persistent
, persistent-sqlite, pretty-relative-time, pretty-show, process
, smos-cli, smos-data, smos-data-gen, smos-directory, sydtest
, sydtest-discover, text, time, validity, validity-path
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
    validity validity-path
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    base genvalidity genvalidity-path genvalidity-sydtest
    genvalidity-sydtest-hashable opt-env-conf-test smos-data-gen
    sydtest
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "smos-notify";
}
