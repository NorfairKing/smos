{-# LANGUAGE RecordWildCards #-}

module Smos.Sync.Client.Command.Login where

import Smos.CLI.Logging
import Smos.Client
import Smos.Sync.Client.Env
import Smos.Sync.Client.OptParse

loginSmosSyncClient :: Settings -> IO ()
loginSmosSyncClient Settings {..} =
  withClientEnv settingsServerUrl $ \cenv ->
    withClientVersionCheck cenv $
      runFilteredLogger settingsLogLevel $
        withLogin cenv settingsSessionPath settingsUsername settingsPassword (const $ pure ())
