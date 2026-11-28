{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.JobHunt.Command.Init
  ( smosJobHuntInit,
    initApplicationProject,
    initSmosFilePath,
    initSmosFile,
  )
where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Logger
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Path
import Path.IO
import Smos.Data
import Smos.JobHunt.OptParse
import Smos.Report.Time
import System.Exit

smosJobHuntInit :: (MonadIO m, MonadLogger m) => Settings -> InitSettings -> m ()
smosJobHuntInit Settings {..} initSettings =
  void $
    initApplicationProject
      settingsJobHuntDirectory
      settingsGoal
      settingsWaitingThreshold
      initSettings

initApplicationProject :: (MonadIO m, MonadLogger m) => Path Abs Dir -> Maybe PropertyValue -> Maybe Time -> InitSettings -> m (Path Abs File)
initApplicationProject pd mGoal mWaitingThreshold InitSettings {..} = do
  now <- liftIO getCurrentTime
  case (,)
    <$> initSmosFilePath initSettingsCompany
    <*> initSmosFile now initSettingsCompany initSettingsContactEmail initSettingsUrl mGoal mWaitingThreshold of
    Nothing -> liftIO $ die "Failed to produce a valid smos file."
    Just (relFile, smosFile) -> do
      let projectFile = pd </> relFile
      exists <- doesFileExist projectFile
      if exists
        then liftIO $ die $ concat ["ERROR: not overriding existing smos file: ", fromAbsFile projectFile]
        else do
          logInfoN $ T.pack $ unwords ["Writing job application project to", fromAbsFile projectFile]
          liftIO $ writeSmosFile projectFile smosFile
          pure projectFile

initSmosFilePath :: Text -> Maybe (Path Rel File)
initSmosFilePath companyName =
  parseRelFile $
    mconcat
      [ T.unpack (T.replace " " "-" (T.toLower companyName)),
        ".smos"
      ]

initSmosFile :: UTCTime -> Text -> Maybe Text -> Maybe Text -> Maybe PropertyValue -> Maybe Time -> Maybe SmosFile
initSmosFile now companyName mEmailAddress mUrl mGoalProperty mWaitingThreshold = do
  titleEntry'' <- newEntry <$> header (T.pack (concat [T.unpack companyName, " Application"]))
  titleEntry' <- entrySetState now (Just "TODO") titleEntry''
  goalProperty <- case mGoalProperty of
    Nothing -> propertyValue $ T.pack (concat ["Apply at ", T.unpack companyName])
    Just gp -> pure gp
  mEmailAddressProperty <- mapM propertyValue mEmailAddress
  mUrlProperty <- mapM propertyValue mUrl
  let titleEntry =
        titleEntry'
          { entryProperties =
              M.fromList $
                concat
                  [ [("goal", goalProperty)],
                    [("email_address", emailAddressProperty) | emailAddressProperty <- maybeToList mEmailAddressProperty],
                    [("url", urlProperty) | urlProperty <- maybeToList mUrlProperty]
                  ]
          }
  applyEntry' <- newEntry <$> header "Apply"
  applyEntry <- entrySetState now (Just "DONE") applyEntry'
  waitingEntry'' <- newEntry <$> header (T.pack (concat ["for a response to my application from ", T.unpack companyName]))
  waitingEntry' <- entrySetState now (Just "WAITING") waitingEntry''
  waitingThresholdPropertyName <- propertyName "waiting_threshold"
  waitingThresholdProperty <- propertyValue (renderTime (fromMaybe (TimeWeeks 3) mWaitingThreshold))
  let waitingEntry = entrySetProperty waitingThresholdPropertyName waitingThresholdProperty waitingEntry'
  pure $
    makeSmosFile
      [ Node
          titleEntry
          [ Node applyEntry [],
            Node waitingEntry []
          ]
      ]
