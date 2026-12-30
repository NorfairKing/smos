{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Sync.Client.OptParse
  ( Instructions (..),
    Dispatch (..),
    SyncSettings (..),
    IgnoreFiles (..),
    EmptyDirs (..),
    Settings (..),
    getInstructions,
  )
where

import Autodocodec
import Control.Arrow (left)
import Control.Monad.Logger
import qualified Data.Text as T
import OptEnvConf
import Path
import Path.IO
import Paths_smos_sync (version)
import Servant.Client as Servant
import Smos.API
import Smos.CLI.OptParse
import Smos.Client
import Smos.Data (renderValidationChains)
import Smos.Directory.Resolution

getInstructions :: IO Instructions
getInstructions =
  runSettingsParser version $
    unlines $
      concat
        ( [ [ "Smos' sync client",
              ""
            ],
            clientVersionsHelpMessage
          ] ::
            [[String]]
        )

data Instructions
  = Instructions
      !Dispatch
      !Settings

instance HasParser Instructions where
  settingsParser =
    withSmosConfig $
      Instructions
        <$> settingsParser
        <*> settingsParser

data Dispatch
  = DispatchRegister
  | DispatchLogin
  | DispatchSync !SyncSettings

instance HasParser Dispatch where
  settingsParser =
    commands
      [ command "register" "Register at a sync server" $
          pure DispatchRegister,
        command "login" "Login at a sync server" $
          pure DispatchLogin,
        command "sync" "Sync with a sync server" $
          DispatchSync <$> settingsParser,
        defaultCommand "sync"
      ]

data SyncSettings = SyncSettings
  { syncSettingsContentsDir :: !(Path Abs Dir),
    syncSettingsUUIDFile :: !(Path Abs File),
    syncSettingsMetadataDB :: !(Path Abs File),
    syncSettingsBackupDir :: !(Path Abs Dir),
    syncSettingsIgnoreFiles :: !IgnoreFiles,
    syncSettingsEmptyDirs :: !EmptyDirs
  }
  deriving (Show)

instance HasParser SyncSettings where
  settingsParser = parseSyncSettings

{-# ANN parseSyncSettings ("NOCOVER" :: String) #-}
parseSyncSettings :: OptEnvConf.Parser SyncSettings
parseSyncSettings = checkMapEither
  ( \ss ->
      case stripProperPrefix (syncSettingsContentsDir ss) (syncSettingsMetadataDB ss) of
        Nothing -> Right ss
        Just _ -> Left "The metadata database must not be in the sync contents directory."
  )
  $ do
    let sub = subConfig_ "sync" . subEnv_ "sync-client"
    syncSettingsContentsDir <-
      mapIO
        ( \(dc, mcd) -> do
            case mcd of
              Nothing -> resolveWorkflowDir dc
              Just d -> pure d
        )
        $ (,)
          <$> settingsParser
          <*> optional
            ( sub $
                directoryPathSetting
                  [ help "The directory to synchronise",
                    name "contents-dir"
                  ]
            )
    ~(syncSettingsUUIDFile, syncSettingsMetadataDB, syncSettingsBackupDir) <-
      sub
        $ mapIO
          ( \(dd, uf, mf, bd) -> do
              syncSettingsUUIDFile <- resolveFile dd uf
              syncSettingsMetadataDB <- resolveFile dd mf
              syncSettingsBackupDir <- resolveDir dd bd
              pure (syncSettingsUUIDFile, syncSettingsMetadataDB, syncSettingsBackupDir)
          )
        $ (,,,)
          <$> choice
            [ directoryPathSetting
                [ help "The directory to store state data in",
                  name "data-dir"
                ],
              runIO $ getXdgDir XdgData (Just smosRelDir)
            ]
          <*> setting
            [ help "The file to store the server uuid in",
              reader str,
              name "uuid-file",
              value "server-uuid.json",
              metavar "FILE_PATH"
            ]
          <*> setting
            [ help "The file to store the synchronisation metadata database in",
              reader str,
              name "metadata-db",
              value "sync-metadata.sqlite3",
              metavar "FILE_PATH"
            ]
          <*> setting
            [ help "The directory to store backups in when a sync conflict happens",
              reader str,
              name "backup-dir",
              value "conflict-backups",
              metavar "FILE_PATH"
            ]
    syncSettingsIgnoreFiles <- sub settingsParser
    syncSettingsEmptyDirs <- sub settingsParser
    pure SyncSettings {..}

data IgnoreFiles
  = IgnoreFilesNothing
  | IgnoreFilesHidden
  deriving (Show, Eq)

instance HasCodec IgnoreFiles where
  codec =
    stringConstCodec
      [ (IgnoreFilesNothing, "nothing"),
        (IgnoreFilesHidden, "hidden")
      ]
      <??> [ "nothing: Don't ignore any files",
             "hidden: Ignore hidden files"
           ]

instance HasParser IgnoreFiles where
  settingsParser =
    let h = help "Which files to ignore"
     in choice
          [ setting
              [ help "Do not ignore hidden files",
                switch IgnoreFilesNothing,
                long "ignore-nothing"
              ],
            setting
              [ help "Ignore hidden files",
                switch IgnoreFilesHidden,
                long "ignore-hidden-files"
              ],
            setting
              [ h,
                reader $
                  eitherReader $ \case
                    "nothing" -> pure IgnoreFilesNothing
                    "no" -> pure IgnoreFilesNothing
                    "hidden" -> pure IgnoreFilesHidden
                    s -> Left $ unwords ["Unknown value for which files to ignore:", show @String s, "Expected one of: no, nothing, hidden."],
                env "IGNORE_FILES",
                metavar "IGNORE_FILES",
                example "no",
                example "nothing",
                example "hidden"
              ],
            setting
              [ h,
                conf "ignore-files",
                valueWithShown (const "hidden") IgnoreFilesHidden
              ]
          ]

data EmptyDirs
  = EmptyDirsRemove
  | EmptyDirsKeep
  deriving (Show, Eq)

instance HasCodec EmptyDirs where
  codec =
    stringConstCodec
      [ (EmptyDirsRemove, "remove"),
        (EmptyDirsKeep, "keep")
      ]
      <??> [ "remove: Remove empty directories after syncing",
             "keep: Keep empty directories after syncing"
           ]

instance HasParser EmptyDirs where
  settingsParser =
    choice
      [ setting
          [ help "Remove empty directories after syncing",
            switch EmptyDirsRemove,
            long "remove-empty-dirs"
          ],
        setting
          [ help "Keep empty directories after syncing",
            switch EmptyDirsKeep,
            long "keep-empty-dirs"
          ],
        setting
          [ help "What to do with empty directories after syncing",
            reader $
              eitherReader $ \case
                "remove" -> pure EmptyDirsRemove
                "keep" -> pure EmptyDirsKeep
                s -> Left $ unwords ["Unknown value for what to do with empty directories:", show @String s, "Expected one of: remove, keep."],
            env "EMPTY_DIRS",
            metavar "EMPTY_DIR"
          ],
        setting
          [ help "What to do with empty directories after syncing",
            conf "empty-directories",
            valueWithShown (const "keep") EmptyDirsKeep
          ]
      ]

data Settings = Settings
  { settingsServerUrl :: !BaseUrl,
    settingsLogLevel :: !LogLevel,
    settingsUsername :: !(Maybe Username),
    settingsPassword :: !(Maybe Password),
    settingsSessionPath :: !(Path Abs File)
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = do
  let sub = subConfig_ "sync" . subEnv_ "sync-client"
  settingsServerUrl <-
    sub $
      setting
        [ help "The server to sync with",
          reader $ maybeReader parseBaseUrl,
          name "server-url",
          metavar "URL",
          example "https://api.smos.online"
        ]
  settingsLogLevel <- sub settingsParser
  settingsUsername <-
    optional $
      sub $
        setting
          [ help "The username to login to the sync server",
            reader $ eitherReader $ (left renderValidationChains . parseUsernameWithError) . T.pack,
            name "username",
            metavar "USERNAME"
          ]
  settingsPassword <-
    optional $
      sub $
        mkPassword
          <$> secretTextFileOrBareSetting
            [ help "The password to login to the sync server",
              name "password",
              metavar "PASSWORD"
            ]
  settingsSessionPath <-
    sub
      $ mapIO
        ( \(cd, sp) -> do
            resolveFile cd sp
        )
      $ (,)
        <$> choice
          [ directoryPathSetting
              [ help "The directory to cache state data in",
                name "cache-dir"
              ],
            runIO $ getXdgDir XdgCache (Just smosRelDir)
          ]
        <*> setting
          [ help "The path to store the login session",
            reader str,
            name "session-path",
            value "sync-session.dat",
            metavar "FILE_PATH"
          ]
  pure Settings {..}

smosRelDir :: Path Rel Dir
smosRelDir = [reldir|smos|]
