{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Directory.OptParse where

import OptEnvConf
import Path

data DirectorySettings = DirectorySettings
  { directorySettingsConfigWorkflowFileSpec :: !WorkflowDirSpec,
    directorySettingsConfigArchiveFileSpec :: !ArchiveDirSpec,
    directorySettingsConfigProjectsFileSpec :: !ProjectsDirSpec,
    directorySettingsConfigArchivedProjectsFileSpec :: !ArchivedProjectsDirSpec
  }

instance HasParser DirectorySettings where
  settingsParser = parseDirectorySettings

{-# ANN parseDirectorySettings ("NOCOVER" :: String) #-}
parseDirectorySettings :: Parser DirectorySettings
parseDirectorySettings = do
  directorySettingsConfigWorkflowFileSpec <- settingsParser
  directorySettingsConfigArchiveFileSpec <- settingsParser
  directorySettingsConfigProjectsFileSpec <- settingsParser
  directorySettingsConfigArchivedProjectsFileSpec <- settingsParser
  pure DirectorySettings {..}

defaultDirectorySettings :: DirectorySettings
defaultDirectorySettings =
  DirectorySettings
    { directorySettingsConfigWorkflowFileSpec = defaultWorkflowDirSpec,
      directorySettingsConfigArchiveFileSpec = defaultArchiveDirSpec,
      directorySettingsConfigProjectsFileSpec = defaultProjectsDirSpec,
      directorySettingsConfigArchivedProjectsFileSpec = defaultArchivedProjectsDirSpec
    }

data WorkflowDirSpec
  = WorkflowDirSpecInHome !(Path Rel Dir)
  | WorkflowDirSpecAbsolute !(Path Abs Dir)

instance HasParser WorkflowDirSpec where
  settingsParser =
    choice
      [ WorkflowDirSpecAbsolute
          <$> directoryPathSetting
            [ help "The workflow directory",
              name "workflow-dir"
            ],
        pure defaultWorkflowDirSpec
      ]

defaultWorkflowDirSpec :: WorkflowDirSpec
defaultWorkflowDirSpec = WorkflowDirSpecInHome [reldir|workflow|]

data ArchiveDirSpec
  = ArchiveDirSpecInWorkflow !(Path Rel Dir)
  | ArchiveDirSpecInHome !(Path Rel Dir)
  | ArchiveDirSpecAbsolute !(Path Abs Dir)

instance HasParser ArchiveDirSpec where
  settingsParser =
    choice
      [ ArchiveDirSpecAbsolute
          <$> directoryPathSetting
            [ help "The archive directory",
              name "archive-dir"
            ],
        pure defaultArchiveDirSpec
      ]

defaultArchiveDirSpec :: ArchiveDirSpec
defaultArchiveDirSpec = ArchiveDirSpecInWorkflow [reldir|archive|]

data ProjectsDirSpec
  = ProjectsDirSpecInWorkflow !(Path Rel Dir)
  | ProjectsDirSpecInHome !(Path Rel Dir)
  | ProjectsDirSpecAbsolute !(Path Abs Dir)

instance HasParser ProjectsDirSpec where
  settingsParser =
    choice
      [ ProjectsDirSpecAbsolute
          <$> directoryPathSetting
            [ help "The projects directory",
              name "projects-dir"
            ],
        pure defaultProjectsDirSpec
      ]

defaultProjectsDirSpec :: ProjectsDirSpec
defaultProjectsDirSpec = ProjectsDirSpecInWorkflow [reldir|projects|]

data ArchivedProjectsDirSpec
  = ArchivedProjectsDirSpecInArchive !(Path Rel Dir)
  | ArchivedProjectsDirSpecInHome !(Path Rel Dir)
  | ArchivedProjectsDirSpecAbsolute !(Path Abs Dir)

instance HasParser ArchivedProjectsDirSpec where
  settingsParser =
    choice
      [ ArchivedProjectsDirSpecAbsolute
          <$> directoryPathSetting
            [ help "The archived projects directory",
              name "archived-projects-dir"
            ],
        pure defaultArchivedProjectsDirSpec
      ]

defaultArchivedProjectsDirSpec :: ArchivedProjectsDirSpec
defaultArchivedProjectsDirSpec = ArchivedProjectsDirSpecInArchive [reldir|projects|]
