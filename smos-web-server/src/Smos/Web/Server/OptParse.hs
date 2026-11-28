{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Web.Server.OptParse
  ( Settings (..),
    getSettings,
  )
where

import Control.Monad.Logger
import Data.Text (Text)
import OptEnvConf
import Paths_smos_web_server (version)
import Servant.Client
import Smos.CLI.OptParse ()
import Smos.Client
import Smos.Data

getSettings :: IO Settings
getSettings =
  runSettingsParser version $
    unlines $
      concat
        [ ["Smos' web server", ""],
          readWriteDataVersionsHelpMessage,
          clientVersionsHelpMessage
        ]

data Settings = Settings
  { settingsLogLevel :: !LogLevel,
    settingsPort :: !Int,
    settingsDocsUrl :: !(Maybe BaseUrl),
    settingsAPIUrl :: !BaseUrl,
    settingsWebUrl :: !BaseUrl,
    settingsGoogleAnalyticsTracking :: !(Maybe Text),
    settingsGoogleSearchConsoleVerification :: !(Maybe Text)
  }
  deriving (Show)

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = subEnv_ "smos-web-server" $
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
    settingsDocsUrl <-
      optional $
        setting
          [ help "The url to the docs site to refer to",
            reader $ maybeReader parseBaseUrl,
            name "docs-url",
            metavar "URL"
          ]
    settingsAPIUrl <-
      setting
        [ help "The url for the api to use",
          reader $ maybeReader parseBaseUrl,
          name "api-url",
          metavar "URL"
        ]
    settingsWebUrl <-
      setting
        [ help "The url that this web server is served from",
          reader $ maybeReader parseBaseUrl,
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
