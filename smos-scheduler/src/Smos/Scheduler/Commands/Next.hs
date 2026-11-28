{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Scheduler.Commands.Next (next) where

import Control.Monad.IO.Class
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Time.Zones
import Smos.CLI.Formatting
import Smos.CLI.Logging
import Smos.Data.Types
import Smos.Report.Time
import Smos.Scheduler.History
import Smos.Scheduler.OptParse
import Smos.Scheduler.Recurrence
import Smos.Scheduler.Schedule
import System.Cron (serializeCronSchedule)
import Text.Colour
import Text.Colour.Term
import Text.Time.Pretty

next :: Settings -> IO ()
next Settings {..} = runFilteredLogger settingsLogLevel $ do
  zone <- liftIO loadLocalTZ
  now <- liftIO getCurrentTime
  let nowLocal = utcToLocalTimeTZ zone now
  rh <- liftIO $ readReccurrenceHistory settingsDirectorySettings
  let headerRow = map (underline . fore white) ["Schedule item", "Recurrence", "Last activation", "Next activation"]
  let nextRows = flip map (M.toList (unSchedule settingsSchedule)) $ \(sn, si) ->
        let mLastRun = computeLastRun rh sn
            mNextRun = computeNextRun nowLocal rh sn si
         in NextRow
              { nextRowDescription = fromMaybe (unPropertyValue sn) (scheduleItemDescription si),
                nextRowRecurrence = scheduleItemRecurrence si,
                nextRowLastRun = mLastRun,
                nextRowNextRun = mNextRun
              }

  liftIO $
    putChunksLocale $
      formatAsBicolourTable settingsColourSettings $
        headerRow : map (renderNextRow zone now) nextRows

data NextRow = NextRow
  { nextRowDescription :: !Text,
    nextRowRecurrence :: !Recurrence,
    nextRowLastRun :: !(Maybe LocalTime),
    nextRowNextRun :: !(Either HaircutNextRun RentNextRun)
  }

renderNextRow :: TZ -> UTCTime -> NextRow -> [Chunk]
renderNextRow zone now NextRow {..} =
  let nowLocal = utcToLocalTimeTZ zone now
      prettyRelative :: LocalTime -> String
      prettyRelative = renderTimeAgoAuto . timeAgo . diffLocalTime nowLocal
   in [ fore blue $ chunk nextRowDescription,
        fore magenta . chunk $
          case nextRowRecurrence of
            RecurrenceHaircut t -> renderTime t
            RecurrenceRent cs -> serializeCronSchedule cs,
        fore yellow . chunk . T.pack $ case nextRowLastRun of
          Nothing -> ""
          Just lastRun ->
            unwords
              [ formatTime defaultTimeLocale "%F %H:%M" lastRun,
                "-",
                prettyRelative lastRun
              ],
        fore yellow . chunk . T.pack $ case nextRowNextRun of
          Left hnr -> case hnr of
            HaircutNextRunDoNotActivate -> "still in progress"
            HaircutNextRunActivateHaircutImmediately ->
              unwords
                [ formatTime defaultTimeLocale "%F %H:%M" nowLocal,
                  "-",
                  prettyRelative nowLocal
                ]
            HaircutNextRunActivateHaircutNoSoonerThan nextRun ->
              unwords
                [ formatTime defaultTimeLocale "%F %H:%M" nextRun,
                  "-",
                  prettyRelative nextRun
                ]
          Right rnr -> case rnr of
            RentNextRunDoNotActivate -> "never (again)"
            RentNextRunActivateRentImmediatelyAsIfAt nextRun ->
              unwords
                [ formatTime defaultTimeLocale "%F %H:%M" nextRun,
                  "-",
                  prettyRelative nextRun
                ]
            RentNextRunActivateRentNoSoonerThan nextRun ->
              unwords
                [ formatTime defaultTimeLocale "%F %H:%M" nextRun,
                  "-",
                  prettyRelative nextRun
                ]
      ]
