{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Archive.Commands.File
  ( smosArchiveFile,

    -- ** Helper functions
    determineToFile,
    NotInWorkflowDir (..),
    destinationFile,
    parseArchiveFileTimestamp,
    archiveTimeFormat,
    checkFromFile,
    ArchiveCheckResult (..),
    dealWithArchiveCheckResult,
    moveToArchive,
    ArchiveMoveResult (..),
    dealWithArchiveMoveResult,
    prepareToArchive,
  )
where

import Control.Monad.Catch
import Control.Monad.Reader
import Data.Maybe
import qualified Data.Text as T
import Data.Time
import Data.Tree
import Path
import Path.IO
import Smos.Archive.Env
import Smos.Archive.OptParse
import Smos.CLI.Prompt
import Smos.Data
import Smos.Directory.Resolution
import System.Exit

smosArchiveFile :: Path Abs File -> A ()
smosArchiveFile from = do
  to <- determineToFile from
  liftIO $ do
    sf <- checkFromFile from >>= dealWithArchiveCheckResult from
    moveToArchive from to sf >>= dealWithArchiveMoveResult

determineToFile :: (MonadIO m, MonadReader Settings m) => Path Abs File -> m (Path Abs File)
determineToFile file = do
  workflowDir <- asks (resolveDirWorkflowDir . settingsDirectorySettings) >>= liftIO
  archiveDir <- asks (resolveDirArchiveDir . settingsDirectorySettings) >>= liftIO
  lt <- liftIO getLocalTime
  liftIO $ destinationFile lt workflowDir archiveDir file

destinationFile ::
  (MonadThrow m) =>
  LocalTime ->
  -- | Workflow dir
  Path Abs Dir ->
  -- | Archive dir
  Path Abs Dir ->
  -- | File to archive
  Path Abs File ->
  -- | Archive file
  m (Path Abs File)
destinationFile lt workflowDir archiveDir file = do
  case stripProperPrefix workflowDir file of
    Nothing -> throwM (NotInWorkflowDir workflowDir file)
    Just rf -> do
      let mext = fileExtension rf :: Maybe String
      let withoutExt = dropExtensions rf
      let newRelFile = concat [fromRelFile withoutExt, "_", formatTime defaultTimeLocale archiveTimeFormat lt]
      arf' <- parseRelFile newRelFile
      arf'' <- maybe (pure arf') (`addExtension` arf') mext
      pure $ archiveDir </> arf''

parseArchiveFileTimestamp :: Path abs File -> Maybe LocalTime
parseArchiveFileTimestamp f = do
  let name = filename f
  let withoutExt = fromRelFile (maybe name fst (splitExtension name))
  let lastPart = reverse . take (length ("2025-01-28_181143" :: String)) . reverse $ withoutExt
  parseTimeM False defaultTimeLocale archiveTimeFormat lastPart

dropExtensions :: Path b File -> Path b File
dropExtensions f = maybe f (dropExtensions . fst) (splitExtension f)

archiveTimeFormat :: String
archiveTimeFormat = "%F_%H%M%S"

data NotInWorkflowDir = NotInWorkflowDir !(Path Abs Dir) !(Path Abs File)
  deriving (Show)

instance Exception NotInWorkflowDir where
  displayException (NotInWorkflowDir workflowDir file) =
    unlines
      [ "The smos file",
        fromAbsFile file,
        "is not in the smos workflow directory",
        fromAbsDir workflowDir
      ]

data ArchiveCheckResult
  = ArchiveCheckResultFileToArchiveDoesNotExist
  | ArchiveCheckResultNotASmosFile !String
  | ArchiveCheckResultNotAllDone !SmosFile
  | ArchiveCheckResultReadyTo !SmosFile

checkFromFile :: Path Abs File -> IO ArchiveCheckResult
checkFromFile from = do
  mErrOrSF <- readSmosFile from
  pure $ case mErrOrSF of
    Nothing -> ArchiveCheckResultFileToArchiveDoesNotExist
    Just (Left err) -> ArchiveCheckResultNotASmosFile (renderSmosFileParseError err)
    Just (Right sf) ->
      let allDone =
            all
              (all (maybe True todoStateIsDone . entryState) . flatten)
              (unSmosFile sf)
       in if allDone
            then ArchiveCheckResultReadyTo sf
            else ArchiveCheckResultNotAllDone sf

dealWithArchiveCheckResult :: Path Abs File -> ArchiveCheckResult -> IO SmosFile
dealWithArchiveCheckResult from = \case
  ArchiveCheckResultReadyTo sf -> pure sf
  ArchiveCheckResultFileToArchiveDoesNotExist -> die $ unwords ["File does not exist:", fromAbsFile from]
  ArchiveCheckResultNotASmosFile err -> die $ unlines [unwords ["The file to archive doesn't look like a smos file:", fromAbsFile from], err]
  ArchiveCheckResultNotAllDone sf -> do
    res <-
      promptYesNo YesNoNo $
        T.pack $
          unlines
            [ unwords ["Not all entries in", fromAbsFile from, "are done."],
              "Are you sure that you want to archive it?",
              "All remaining non-done entries will be set to CANCELLED."
            ]
    case res of
      YesNoYes -> pure sf
      YesNoNo -> die "Not archiving."

data ArchiveMoveResult
  = ArchiveMoveResultDestinationAlreadyExists !(Path Abs File)
  | ArchiveMoveResultArchivedSuccesfully

moveToArchive :: (MonadIO m) => Path Abs File -> Path Abs File -> SmosFile -> m ArchiveMoveResult
moveToArchive from to sf = do
  ensureDir $ parent to
  e2 <- doesFileExist to
  if e2
    then pure $ ArchiveMoveResultDestinationAlreadyExists to
    else do
      now <- liftIO getCurrentTime
      let archivedSmosFile = prepareToArchive now sf
      liftIO $ writeSmosFile to archivedSmosFile
      removeFile from
      pure ArchiveMoveResultArchivedSuccesfully

dealWithArchiveMoveResult :: ArchiveMoveResult -> IO ()
dealWithArchiveMoveResult = \case
  ArchiveMoveResultArchivedSuccesfully -> pure ()
  ArchiveMoveResultDestinationAlreadyExists dest -> die $ unlines ["The destination file already exists:", fromAbsFile dest]

prepareToArchive :: UTCTime -> SmosFile -> SmosFile
prepareToArchive now = smosFileClockOutEverywhere now . setAllUndoneToCancelled now

setAllUndoneToCancelled :: UTCTime -> SmosFile -> SmosFile
setAllUndoneToCancelled now sf = makeSmosFile $ map (fmap go) (unSmosFile sf)
  where
    go :: Entry -> Entry
    go e = case entryState e of
      Nothing -> e
      Just s ->
        if todoStateIsDone s
          then e
          else fromMaybe e $ entrySetState now (Just "CANCELLED") e
