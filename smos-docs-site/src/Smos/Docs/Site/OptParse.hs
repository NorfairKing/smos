{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Docs.Site.OptParse
  ( Settings (..),
    getSettings,
  )
where

import Control.Monad.Logger
import Data.Text (Text)
import OptEnvConf
import Paths_smos_docs_site (version)
import Smos.CLI.Logging ()

getSettings :: IO Settings
getSettings = runSettingsParser version "Smos' docs site"

data Settings = Settings
  { settingsLogLevel :: !LogLevel,
    settingsPort :: !Int,
    settingsAPIServerUrl :: !(Maybe Text),
    settingsWebServerUrl :: !(Maybe Text),
    settingsGoogleAnalyticsTracking :: !(Maybe Text),
    settingsGoogleSearchConsoleVerification :: !(Maybe Text)
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = subEnv_ "smos-docs-site" $
  withLocalYamlConfig $ do
    settingsLogLevel <- settingsParser
    settingsPort <-
      setting
        [ help "The port to serve web requests on",
          reader auto,
          name "port",
          value 8080,
          metavar "PORT"
        ]
    settingsAPIServerUrl <-
      optional $
        setting
          [ help "The url for the api to use",
            reader str,
            name "api-url",
            metavar "URL"
          ]
    settingsWebServerUrl <-
      optional $
        setting
          [ help "The url for the web server to refer to",
            reader str,
            name "web-url",
            metavar "URL"
          ]
    settingsGoogleAnalyticsTracking <-
      optional $
        setting
          [ help "The Google analytics tracking code",
            reader str,
            name "google-analytics-tracking",
            metavar "CODE"
          ]
    settingsGoogleSearchConsoleVerification <-
      optional $
        setting
          [ help "The Google search console verification code",
            reader str,
            name "google-search-console-verification",
            metavar "CODE"
          ]
    pure Settings {..}
