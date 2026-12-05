{ mkDerivation, aeson, autodocodec, autodocodec-yaml, autoexporter
, base, bytestring, cmark-gfm, containers, data-default, file-embed
, filepath, fsnotify, lib, monad-logger, opt-env-conf
, opt-env-conf-test, path, path-io, prometheus
, prometheus-ghc-stats, prometheus-wai, raw-strings-qq
, safe-coloured-text, semver, shakespeare, smos, smos-archive
, smos-calendar-import, smos-cli, smos-client, smos-data
, smos-github, smos-jobhunt, smos-notify, smos-query, smos-report
, smos-scheduler, smos-server, smos-single, smos-sync
, smos-web-assets, smos-web-server, sydtest, sydtest-discover
, template-haskell, template-haskell-reload, text, time, wai-extra
, warp, yaml, yesod, yesod-autoreload, yesod-sitemap, yesod-static
, yesod-static-remote
}:
mkDerivation {
  pname = "smos-docs-site";
  version = "0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec autodocodec-yaml base bytestring cmark-gfm
    containers data-default file-embed filepath fsnotify monad-logger
    opt-env-conf path path-io prometheus prometheus-ghc-stats
    prometheus-wai raw-strings-qq safe-coloured-text semver shakespeare
    smos smos-archive smos-calendar-import smos-cli smos-client
    smos-data smos-github smos-jobhunt smos-notify smos-query
    smos-report smos-scheduler smos-server smos-single smos-sync
    smos-web-assets smos-web-server template-haskell
    template-haskell-reload text time wai-extra warp yaml yesod
    yesod-autoreload yesod-sitemap yesod-static yesod-static-remote
  ];
  libraryToolDepends = [ autoexporter ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    base opt-env-conf opt-env-conf-test smos smos-archive
    smos-calendar-import smos-github smos-jobhunt smos-notify
    smos-query smos-scheduler smos-sync sydtest
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/smos#readme";
  license = lib.licenses.mit;
  mainProgram = "smos-docs-site";
}
