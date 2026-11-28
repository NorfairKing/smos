{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Directory.Resolution where

import Path
import Path.IO
import Smos.Directory.OptParse

resolveWorkflowDir :: WorkflowDirSpec -> IO (Path Abs Dir)
resolveWorkflowDir =
  \case
    WorkflowDirSpecInHome rp -> getHomeDir >>= (`resolveDir` fromRelDir rp)
    WorkflowDirSpecAbsolute ad -> pure ad

resolveArchiveDir :: Path Abs Dir -> ArchiveDirSpec -> IO (Path Abs Dir)
resolveArchiveDir wd =
  \case
    ArchiveDirSpecInWorkflow ard -> pure $ wd </> ard
    ArchiveDirSpecInHome ard -> (</> ard) <$> getHomeDir
    ArchiveDirSpecAbsolute aad -> pure aad

resolveProjectsDir :: Path Abs Dir -> ProjectsDirSpec -> IO (Path Abs Dir)
resolveProjectsDir wd =
  \case
    ProjectsDirSpecInWorkflow ard -> pure $ wd </> ard
    ProjectsDirSpecInHome ard -> (</> ard) <$> getHomeDir
    ProjectsDirSpecAbsolute aad -> pure aad

resolveArchivedProjectsDir :: Path Abs Dir -> ArchivedProjectsDirSpec -> IO (Path Abs Dir)
resolveArchivedProjectsDir ad =
  \case
    ArchivedProjectsDirSpecInArchive ard -> pure $ ad </> ard
    ArchivedProjectsDirSpecInHome ard -> (</> ard) <$> getHomeDir
    ArchivedProjectsDirSpecAbsolute aad -> pure aad

resolveDirWorkflowDir :: DirectorySettings -> IO (Path Abs Dir)
resolveDirWorkflowDir DirectorySettings {..} = resolveWorkflowDir directorySettingsConfigWorkflowFileSpec

resolveDirArchiveDir :: DirectorySettings -> IO (Path Abs Dir)
resolveDirArchiveDir DirectorySettings {..} = do
  wd <- resolveWorkflowDir directorySettingsConfigWorkflowFileSpec
  resolveArchiveDir wd directorySettingsConfigArchiveFileSpec

resolveDirProjectsDir :: DirectorySettings -> IO (Path Abs Dir)
resolveDirProjectsDir DirectorySettings {..} = do
  wd <- resolveWorkflowDir directorySettingsConfigWorkflowFileSpec
  resolveProjectsDir wd directorySettingsConfigProjectsFileSpec

resolveDirArchivedProjectsDir :: DirectorySettings -> IO (Path Abs Dir)
resolveDirArchivedProjectsDir DirectorySettings {..} = do
  wd <- resolveWorkflowDir directorySettingsConfigWorkflowFileSpec
  ad <- resolveArchiveDir wd directorySettingsConfigArchiveFileSpec
  resolveArchivedProjectsDir ad directorySettingsConfigArchivedProjectsFileSpec
