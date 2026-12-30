{ mkDerivation, async, base, bytestring, containers, deepseq
, dirforest, genvalidity, genvalidity-bytestring
, genvalidity-persistent, genvalidity-sydtest
, genvalidity-sydtest-persistent, genvalidity-time, http-client
, http-client-tls, http-types, ical, lib, mergeful, microlens, mtl
, opt-env-conf, opt-env-conf-test, path, path-io, persistent
, persistent-sqlite, QuickCheck, semver, servant
, servant-auth-client, servant-auth-server, servant-client
, smos-api, smos-api-gen, smos-client, smos-data, smos-data-gen
, smos-directory-gen, smos-report, smos-server, smos-sync, sydtest
, sydtest-discover, sydtest-persistent-sqlite, sydtest-wai, text
, time, typed-uuid, tz, unliftio, uuid, yaml, zip, zstd
}:
mkDerivation {
  pname = "smos-server-gen";
  version = "0.10.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base bytestring containers deepseq dirforest genvalidity
    genvalidity-bytestring genvalidity-sydtest http-client
    http-client-tls http-types mergeful microlens opt-env-conf path
    persistent-sqlite QuickCheck semver servant-auth-client
    servant-auth-server servant-client smos-api-gen smos-client
    smos-data smos-data-gen smos-directory-gen smos-server smos-sync
    sydtest sydtest-wai text unliftio yaml
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    async base bytestring containers dirforest genvalidity-bytestring
    genvalidity-persistent genvalidity-sydtest
    genvalidity-sydtest-persistent genvalidity-time http-types ical
    mergeful mtl opt-env-conf-test path path-io persistent QuickCheck
    servant servant-client smos-api smos-client smos-data smos-data-gen
    smos-directory-gen smos-report smos-server sydtest
    sydtest-persistent-sqlite time typed-uuid tz uuid zip zstd
  ];
  testToolDepends = [ sydtest-discover ];
  license = lib.licenses.mit;
  mainProgram = "smos-server-end-to-end-test";
}
