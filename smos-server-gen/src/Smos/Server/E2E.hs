{-# LANGUAGE OverloadedStrings #-}

module Smos.Server.E2E (runSmosServerEndToEndTest) where

import Network.HTTP.Client.TLS
import OptEnvConf
import Paths_smos_server_gen (version)
import Servant.Client
import Smos.Client
import Smos.Server.E2E.LoginSpec
import Smos.Server.E2E.MonetisationSpec
import Smos.Server.E2E.VersionSpec
import Test.Syd

runSmosServerEndToEndTest :: IO ()
runSmosServerEndToEndTest = do
  (bu, testSettings) <-
    runParser version "End-to-end tests for a running smos server" $
      (,)
        <$> setting
          [ help "The server to test",
            reader $ maybeReader parseBaseUrl,
            env "SMOS_SERVER_URL",
            metavar "URL",
            example "api.testing.smos.online"
          ]
        <*> settingsParser

  man <- newTlsManager
  let cenv = mkClientEnv man bu

  serverVersion <- runClientOrDie cenv clientGetApiVersion

  sydTestWith testSettings $
    doNotRandomiseExecutionOrder $
      sequential $
        -- We list these specs manually because we will want to pass in the server version in certain places
        beforeAll (pure cenv) $ do
          Smos.Server.E2E.VersionSpec.spec
          Smos.Server.E2E.LoginSpec.spec serverVersion
          Smos.Server.E2E.MonetisationSpec.spec serverVersion
