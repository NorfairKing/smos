{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Single.OptParse
  ( Settings (..),
    getSettings,
  )
where

import Control.Arrow (left)
import qualified Data.Text as T
import OptEnvConf
import Path
import Paths_smos_single (version)
import Smos.CLI.OptParse
import Smos.Data
import Smos.Directory.OptParse

getSettings :: IO Settings
getSettings =
  runSettingsParser version $
    unlines $
      concat
        [ [ "Smos' Single-task tool",
            ""
          ],
          writeDataVersionsHelpMessage
        ]

data Settings = Settings
  { settingsTask :: !Header,
    settingsTaskFile :: !(Maybe (Path Rel File)),
    settingsWorkflowDirSpec :: !WorkflowDirSpec
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = withSmosConfig $ do
  settingsTask <-
    setting
      [ help "The task. Pass any number of arguments and they will be interpreted as the task together.",
        argument,
        reader $ eitherReader $ (left renderValidationChains . parseHeader) . T.pack,
        metavar "TASK"
      ]
  settingsTaskFile <-
    optional $
      setting
        [ help "The file to put the task in",
          reader $ maybeReader parseRelFile,
          option,
          long "file",
          metavar "FILE_PATH"
        ]
  settingsWorkflowDirSpec <- settingsParser
  pure Settings {..}
