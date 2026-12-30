{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Notify where

import Conduit
import Control.Monad
import Control.Monad.Logger
import qualified Data.Conduit.Combinators as C
import Data.Hashable
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Validity
import Data.Validity.Path ()
import Database.Persist
import Database.Persist.Sqlite
import GHC.Generics (Generic)
import Path
import Path.IO
import Paths_smos_notify
import Smos.CLI.Logging
import Smos.Data
import Smos.Directory.Archive
import Smos.Directory.Resolution
import Smos.Directory.ShouldPrint
import Smos.Directory.Streaming
import Smos.Notify.DB
import Smos.Notify.OptParse
import System.IO
import System.Process
import Text.Show.Pretty (ppShow)
import Text.Time.Pretty

smosNotify :: IO ()
smosNotify = do
  Settings {..} <- getSettings
  runFilteredLogger settingsLogLevel $ do
    mPlayExecutable <- findPlay
    now <- liftIO getZonedTime
    wd <- liftIO $ resolveDirWorkflowDir settingsDirectorySettings
    logDebugN $ T.pack $ unwords ["Opening database at", fromAbsFile settingsDatabase]
    ensureDir $ parent settingsDatabase
    withSqlitePool (T.pack (fromAbsFile settingsDatabase)) 1 $ \pool ->
      flip runSqlPool pool $ do
        runMigration notifyMigration
        notificationEvents <-
          liftIO $ do
            runConduit $
              streamSmosFilesFromWorkflowRel HideArchive settingsDirectorySettings
                .| parseSmosFilesRel wd
                .| printShouldPrint (ShouldPrintWarning stderr)
                .| smosFileEntries
                .| C.concatMap (uncurry (parseNotificationEvent now))
                .| sinkList
        notificationsToSend <- fmap catMaybes $
          forM notificationEvents $ \ne -> do
            let h = hash ne
            mn <- getBy (UniqueSentNotification h)
            case mn of
              Just _ -> do
                logDebugN $ T.pack $ unwords ["Not sending notification for event with hash", show @Int h, "because it has already had a notification sent."]
                pure Nothing -- Already sent, not sending another notification
              Nothing -> pure $ Just ne
        -- Don't play a sound if there are no notifications to send.
        unless (null notificationsToSend) $ do
          logDebugN $ T.pack $ unwords ["Sending", show @Int (length notificationsToSend), "notifications."]
          forM_ notificationsToSend $ \ne -> do
            logInfoN $ T.pack $ unlines ["Sending notification:", ppShow @NotificationEvent ne]
            displayNotification settingsNotifySend (renderNotification now ne)
            let h = hash ne
            logDebugN $ T.pack $ unwords ["Inserting notification with hash", show @Int h]
            let nowUTC = zonedTimeToUTC now
            -- Upsert insteam of insert just in case a two events have the
            -- same hash if we used insert here instead, the program would
            -- crash and the rest of the notifications wouldn't be sent.
            upsertBy
              (UniqueSentNotification h)
              SentNotification
                { sentNotificationHash = h,
                  sentNotificationTime = nowUTC
                }
              [SentNotificationTime =. nowUTC]
          mapM_ playDing mPlayExecutable

data NotificationEvent
  = NotificationEventNotifyTimestamp
      !(Path Rel File)
      !Header
      !(Maybe Contents)
      !TimestampName
      !Timestamp
  deriving (Show, Eq, Generic)

instance Validity NotificationEvent

instance Hashable NotificationEvent where
  hashWithSalt salt = \case
    NotificationEventNotifyTimestamp rf h mc tsn ts ->
      hashWithSalt salt $
        T.concat
          [ T.pack $ fromRelFile rf,
            unHeader h,
            maybe T.empty unContents mc,
            unTimestampName tsn,
            timestampText ts
          ]

renderNotification :: ZonedTime -> NotificationEvent -> Notification
renderNotification now = \case
  NotificationEventNotifyTimestamp rp h mc tsn ts ->
    let nowUTC = zonedTimeToUTC now
        tsLocalTime = timestampLocalTime ts
        tsUTC = localTimeToUTC (zonedTimeZone now) tsLocalTime
     in Notification
          { notificationSummary =
              T.unlines
                [ T.unwords
                    [ unTimestampName tsn,
                      T.pack (concat [T.unpack (T.pack (prettyTimeAuto nowUTC tsUTC)), ","]),
                      "at",
                      T.pack (concat [formatTime defaultTimeLocale "%H:%M" tsLocalTime, ":"])
                    ],
                  unHeader h
                ],
            notificationBody =
              Just $
                T.unlines $
                  concat
                    [ [T.pack $ fromRelFile $ maybe rp fst $ splitExtension rp],
                      maybeToList $ unContents <$> mc
                    ]
          }

-- | What we send to notify-send
data Notification = Notification
  { notificationSummary :: !Text,
    notificationBody :: !(Maybe Text)
  }

parseNotificationEvent :: ZonedTime -> Path Rel File -> Entry -> [NotificationEvent]
parseNotificationEvent now rf e = do
  guard (not (entryIsDone e))
  (tsn, ts) <- M.toList (entryTimestamps e)
  guard $ tsn `elem` ["SCHEDULED", "BEGIN", "DEADLINE"]
  let nowUTC = zonedTimeToUTC now
  lt <- case ts of
    TimestampDay _ -> [] -- Don't notify about day-based timestamps
    TimestampLocalTime lt -> [lt]
  let tsUTC = localTimeToUTC (zonedTimeZone now) lt
  let d = diffUTCTime tsUTC nowUTC
  let minutesAhead = 5
  let timestampIsSoon = d >= 0 && d <= minutesAhead * 60
  guard timestampIsSoon
  guard $ case entryContents e of
    Nothing -> True
    Just cts -> not $ "SMOS_NO_NOTIFY" `T.isInfixOf` unContents cts
  pure $ NotificationEventNotifyTimestamp rf (entryHeader e) (entryContents e) tsn ts

findPlay :: (MonadLogger m, MonadIO m) => m (Maybe (Path Abs File))
findPlay = do
  rp <- liftIO $ parseRelFile "play"
  me <- findExecutable rp
  forM_ me $ \e ->
    logDebugN $ T.pack $ unwords ["Found play executable at:", fromAbsFile e]
  pure me

displayNotification :: (MonadLogger m, MonadIO m) => Path Abs File -> Notification -> m ()
displayNotification e Notification {..} = do
  dd <- liftIO getDataDir
  let logoFile = concat [dd, "/assets/logo.png"]
  logDebugN $ T.pack $ unwords ["Displaying", fromAbsFile e, T.unpack notificationSummary]
  let args =
        [ "--urgency=critical",
          "--app-name=smos",
          concat ["--icon=", logoFile],
          -- We must use '--' here so that any summary or body beginning with
          -- '-' chars is not interpreted as a flag.
          "--",
          T.unpack notificationSummary
        ]
          ++ maybeToList (T.unpack <$> notificationBody)
  logDebugN $ T.pack $ unwords $ fromAbsFile e : map (show @String) args
  liftIO $ callProcess (fromAbsFile e) args

playDing :: (MonadLogger m, MonadIO m) => Path Abs File -> m ()
playDing e = do
  dd <- liftIO getDataDir
  let soundFile = concat [dd, "/assets/ting.wav"]
  logDebugN $ T.pack $ unwords ["Playing", fromAbsFile e, soundFile]
  liftIO $
    callProcess
      (fromAbsFile e)
      [ "--no-show-progress",
        "--volume",
        "0.5",
        soundFile
      ]
