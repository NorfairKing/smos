{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Calendar.Import.OptParse
  ( Settings (..),
    Source (..),
    Origin (..),
    getSettings,
  )
where

import Autodocodec
import Control.Arrow (left)
import Control.Monad.Logger
import qualified Data.ByteString as SB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.URI
import OptEnvConf
import Path
import Path.IO
import Paths_smos_calendar_import (version)
import Smos.CLI.OptParse
import Smos.Data
import Smos.Directory.OptParse

getSettings :: IO Settings
getSettings =
  runSettingsParser version $
    unlines $
      concat
        [ [ "Smos' calendar import tool",
            ""
          ],
          writeDataVersionsHelpMessage
        ]

data Settings = Settings
  { settingsDirectorySettings :: !DirectorySettings,
    settingsLogLevel :: !LogLevel,
    settingsSources :: ![Source],
    settingsDebug :: !Bool
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = withSmosConfig $ do
  settingsDirectorySettings <- settingsParser

  let sub = subConfig_ "calendar" . subEnv_ "calendar"
  settingsLogLevel <- sub settingsParser
  settingsSources <-
    sub $
      checkWithRequiredCapability readSecretCapability $
        checkMapIO (fmap (left renderSourceResolutionError) . resolveSources) $
          setting
            [ help "Calendar sources to import from",
              conf "sources"
            ]
  settingsDebug <-
    sub
      ( setting
          [ switch True,
            long "debug",
            help "Turn on debug output"
          ]
          <|> pure False
      )

  pure Settings {..}

data Source = Source
  { sourceName :: !(Maybe String),
    sourceDestinationFile :: !(Path Rel File),
    sourceOrigin :: !Origin
  }

data Origin
  = OriginWeb !URI
  | OriginFile !(Path Abs File)

data SourceResolutionError = SourceResolutionErrorNoOrigin

renderSourceResolutionError :: SourceResolutionError -> String
renderSourceResolutionError = \case
  SourceResolutionErrorNoOrigin -> "Neither source nor source-file was set."

resolveSources :: [SourceConfiguration] -> IO (Either SourceResolutionError [Source])
resolveSources = fmap sequence . mapM resolveSource

resolveSource :: SourceConfiguration -> IO (Either SourceResolutionError Source)
resolveSource SourceConfiguration {..} = do
  mOriginURIString <- case sourceConfigurationOrigin of
    Just uri -> pure $ Right uri
    Nothing -> case sourceConfigurationOriginFile of
      Just uriFile -> Right . T.unpack . T.strip . TE.decodeUtf8 <$> SB.readFile uriFile
      Nothing -> pure $ Left SourceResolutionErrorNoOrigin
  case mOriginURIString of
    Left e -> pure $ Left e
    Right originURIString -> do
      let sourceName = sourceConfigurationName
      let sourceDestinationFile = sourceConfigurationDestinationFile
      sourceOrigin <- case parseURI originURIString of
        Just uri -> pure $ OriginWeb uri
        Nothing -> do
          putStrLn $ concat ["Couldn't parse into an URI, assuming it's a file: ", originURIString]
          OriginFile <$> resolveFile' originURIString
      pure (Right Source {..})

data SourceConfiguration = SourceConfiguration
  { sourceConfigurationName :: !(Maybe String),
    sourceConfigurationOrigin :: !(Maybe String),
    -- [allow:HsNoFilePath] It may be absolute or relative to the working directory, so it stays text until it is resolved.
    sourceConfigurationOriginFile :: !(Maybe FilePath),
    sourceConfigurationDestinationFile :: !(Path Rel File)
  }

instance HasCodec SourceConfiguration where
  codec =
    object "SourceConfiguration" $
      SourceConfiguration
        <$> optionalFieldOrNull "name" "The name of the source" .= sourceConfigurationName
        <*> optionalFieldOrNullWith
          "source"
          ( codec
              <??> [ "If you are using Google, you want to get the URL that has these labels:",
                     "\"Use this address to access this calendar from other applications without making it public.\"",
                     "\"Warning: Only share this address with those you trust to see all event details for this calendar.\"",
                     "For more info, see https://support.google.com/calendar/answer/37648?hl=en#zippy=%2Cget-your-calendar-view-only."
                   ]
          )
          "the url to fetch or file to import"
          .= sourceConfigurationOrigin
        <*> optionalFieldOrNull
          "source-file"
          "the file that contains the url to fetch or file to import"
          .= sourceConfigurationOriginFile
        <*> requiredField "destination" "The destination path within the workflow directory" .= sourceConfigurationDestinationFile
