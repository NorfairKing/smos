{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Smos.Web.Server.SmosSession where

import Conduit
import Control.Monad.Logger
import qualified Data.Text as T
import Database.Persist.Sqlite as DB
import Path
import Path.IO
import Smos.CLI.Logging
import Smos.Client hiding (Header)
import Smos.Default
import Smos.Directory.OptParse
import Smos.Instance
import Smos.Report.OptParse
import Smos.Sync.Client.Command.Sync
import Smos.Sync.Client.OptParse
import Smos.Terminal
import Smos.Types
import Smos.Web.Server.Foundation
import UnliftIO hiding (Handler)
import Yesod hiding (Header)

withPlaygroundSession ::
  (MonadUnliftIO m) =>
  Path Rel File ->
  (TerminalHandle -> m a) ->
  m a
withPlaygroundSession relFile func =
  withPlaygroundDir $ \workflowDir ->
    withSmosSessionIn workflowDir (StartingPathFile $ workflowDir </> relFile) func

{-# ANN withPlaygroundDir ("NOCOVER" :: String) #-}
withPlaygroundDir :: forall m a. (MonadUnliftIO m) => (Path Abs Dir -> m a) -> m a
withPlaygroundDir func = withRunInIO $ \runInIO ->
  withSystemTempDir "smos-web-server-playground" $ \tempDir ->
    runInIO $
      bracket_
        (ensureDir tempDir)
        (removeDirRecur tempDir)
        (func (toWorkflowDir tempDir))

toWorkflowDir :: Path Abs Dir -> Path Abs Dir
toWorkflowDir = (</> [reldir|workflow|])

withSmosSession ::
  (MonadUnliftIO m, MonadHandler m, HandlerSite m ~ App) =>
  Token ->
  (TerminalHandle -> m a) ->
  m a
withSmosSession token func =
  withReadiedDir token $ \workflowDir ->
    withSmosSessionIn workflowDir (StartingPathDir workflowDir) func

withSmosSessionIn ::
  (MonadUnliftIO m) =>
  Path Abs Dir ->
  StartingPath ->
  (TerminalHandle -> m a) ->
  m a
withSmosSessionIn workflowDir sp func = do
  let reportConfig = reportConfigFor workflowDir
  let config =
        defaultConfig
          { smosConfigReportSettings = reportConfig,
            smosConfigExplainerMode = True,
            smosConfigSandboxMode = True
          }
  withSmosInstance config (Just sp) func

reportConfigFor ::
  Path Abs Dir -> ReportSettings
reportConfigFor workflowDir =
  defaultReportSettings
    { reportSettingsDirectorySettings = directoryConfigFor workflowDir
    }

directoryConfigFor ::
  Path Abs Dir -> DirectorySettings
directoryConfigFor workflowDir =
  defaultDirectorySettings
    { directorySettingsConfigWorkflowFileSpec = WorkflowDirSpecAbsolute workflowDir
    }

{-# ANN withReadiedDir ("NOCOVER" :: String) #-}
withReadiedDir ::
  forall m a.
  (MonadUnliftIO m, MonadHandler m, HandlerSite m ~ App) =>
  Token ->
  (Path Abs Dir -> m a) ->
  m a
withReadiedDir token func =
  withRunInIO $ \runInIO ->
    withSystemTempDir "smos-web-server-user-workflow" $ \dir ->
      runInIO $
        bracket (readyDir dir) unreadyDir (func . toWorkflowDir)
  where
    readyDir :: Path Abs Dir -> m (Path Abs Dir)
    readyDir userDir = do
      let workflowDir = toWorkflowDir userDir
      ensureDir workflowDir
      doSync userDir
      pure userDir
    unreadyDir :: Path Abs Dir -> m ()
    unreadyDir userDir = do
      doSync userDir
    doSync :: Path Abs Dir -> m ()
    doSync userDir = do
      let workflowDir = toWorkflowDir userDir
      backupDir <- resolveDir userDir "sync-conflict-backups"
      dbFile <- resolveFile userDir "sync-metadata.sqlite3"
      uuidFile <- resolveFile userDir "server-uuid.json"
      cenv <- getsYesod appAPIClientEnv
      liftIO $
        runFilteredLogger LevelWarn $
          DB.withSqlitePool (T.pack $ fromAbsFile dbFile) 1 $ \pool -> do
            ensureDir workflowDir
            doActualSync uuidFile pool workflowDir IgnoreFilesHidden backupDir cenv token
      removeEmptyDirs workflowDir
