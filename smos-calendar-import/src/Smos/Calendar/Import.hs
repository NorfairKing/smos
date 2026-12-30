{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Calendar.Import where

import Autodocodec
import qualified Conformance as ICal
import Control.Monad
import Control.Monad.Logger
import Data.Aeson (ToJSON)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import qualified Data.Yaml as Yaml
import qualified ICal
import qualified ICal.Recurrence as ICal
import Network.HTTP.Client as HTTP (HttpException, Manager, requestFromURI, responseBody, setRequestCheckStatus)
import Network.HTTP.Client.TLS as HTTP
import Network.URI (URI)
import Path
import Path.IO
import Smos.CLI.HTTP
import Smos.CLI.Logging
import Smos.Calendar.Import.Filter
import Smos.Calendar.Import.OptParse
import Smos.Calendar.Import.Pick
import Smos.Calendar.Import.Recur
import Smos.Calendar.Import.Render
import Smos.Calendar.Import.ResolveLocal
import Smos.Calendar.Import.ResolveZones
import Smos.Calendar.Import.UTCEvent
import Smos.Data
import Smos.Directory.Resolution
import System.Exit
import UnliftIO

-- Given a list of sources (basically ics files) we want to produce a single smos file (like calendar.smos) that contains all the events.
-- For each event we want an entry with the description in the header.
--
-- Events can recur. We will put each entry in its own tree.
-- For each recurrence, we will put the recurring entries in the subforest of that tree.
-- For recurrence too far into the future we don't want to create any entries.
--
-- To do the import, we will first gather all the timezone information by their id: 'vcTimeZones'.
--
-- Then we will parse each event.
-- Things can go wrong during parsing of the events, but we must not miss any information, so we will produce warnings if anything in the results could be wrong.
-- Each event can have up to two timestamps: maybe a begin and maybe an end.

smosCalendarImport :: IO ()
smosCalendarImport = do
  settings@Settings {..} <- getSettings
  today <- utctDay <$> getCurrentTime
  man <- HTTP.newTlsManager
  results <-
    runFilteredLogger settingsLogLevel $
      mapConcurrently (processSource settings today man) settingsSources
  unless (and results) $ exitWith (ExitFailure 1)

processSource :: Settings -> Day -> HTTP.Manager -> Source -> LoggingT IO Bool
processSource Settings {..} today man Source {..} = do
  let originName = case sourceName of
        Just n -> n
        Nothing -> case sourceOrigin of
          OriginWeb uri -> show @URI uri
          OriginFile fp -> fromAbsFile fp
  let start = addDays (-7) today
  let recurrenceLimit = addDays 30 today
  mCals <- case sourceOrigin of
    OriginWeb uri -> do
      req <- liftIO $ HTTP.setRequestCheckStatus <$> requestFromURI uri
      logInfoN $
        T.pack $
          concat
            [ unwords
                [ "Fetching",
                  fromMaybe "Unnamed source" sourceName,
                  "from:"
                ],
              "\n",
              show @URI uri
            ]
      errOrResp <- httpLbsWithRetry req man
      case errOrResp of
        Left err -> do
          logErrorN $
            T.pack $
              unlines
                [ unwords
                    [ "Failed to fetch source:",
                      fromMaybe "Unnamed source" sourceName
                    ],
                  show @HttpException err
                ]
          pure Nothing
        Right resp -> logLenientResult $ parseCalendarsLenient $ LB.toStrict $ responseBody resp
    OriginFile af -> do
      mContents <- liftIO $ forgivingAbsence $ SB.readFile (fromAbsFile af)
      case mContents of
        Nothing -> do
          logErrorN $
            T.pack $
              unwords
                [ "File not found:",
                  fromAbsFile af
                ]
          pure Nothing
        Just cts -> logLenientResult $ parseCalendarsLenient cts
  case mCals of
    Nothing -> pure False
    Just cals -> do
      let conf =
            ProcessConf
              { processConfDebug = settingsDebug,
                processConfStart = start,
                processConfLimit = recurrenceLimit,
                processConfName = Just originName
              }
      logDebugN $
        T.pack $
          unlines
            [ "Using process conf: ",
              T.unpack (TE.decodeUtf8 (Yaml.encode conf))
            ]
      (sf, fine) <- processCalendars conf cals
      wd <- liftIO $ resolveDirWorkflowDir settingsDirectorySettings
      logInfoN $
        T.pack $
          unwords
            [ "Saving to",
              fromRelFile sourceDestinationFile
            ]
      let fp = wd </> sourceDestinationFile
      liftIO $ writeSmosFile fp sf
      pure fine

-- | Parse a calendar file, and read a calendar without components as having no
-- events.
--
-- RFC 5545 requires a component, so ical refuses such a calendar, but a calendar
-- whose last event was removed can look like that, and refusing it would leave the
-- previously imported events in place.
--
-- The error does not say which calendar it is about, so with more than one
-- calendar it stays an error, because the others may have events.
parseCalendarsLenient ::
  SB.ByteString ->
  Either ICal.ICalParseError (ICal.ICalendar, ICal.Notes ICal.ICalParseFixableError ICal.ICalParseWarning)
parseCalendarsLenient bytes =
  case ICal.runConformLenient (ICal.parseICalendarByteString bytes) of
    Left (ICal.ICalParseErrorCalendar ICal.CalendarParseErrorCalendarWithoutComponents)
      | T.count "BEGIN:VCALENDAR" (TE.decodeLatin1 bytes) == 1 -> Right ([], ICal.Notes [] [])
    errOrCalendars -> errOrCalendars

data ProcessConf = ProcessConf
  { processConfDebug :: !Bool,
    processConfStart :: !Day,
    processConfLimit :: !Day,
    processConfName :: !(Maybe String)
  }
  deriving (ToJSON) via (Autodocodec ProcessConf)

instance HasCodec ProcessConf where
  codec =
    object "ProcessConf" $
      ProcessConf
        <$> optionalFieldWithDefault "debug" False "debug mode"
          .= processConfDebug
        <*> requiredFieldWith "start" dayCodec "start day"
          .= processConfStart
        <*> requiredFieldWith "limit" dayCodec "recurrence limit"
          .= processConfLimit
        <*> optionalField "name" "calendar name"
          .= processConfName

processCalendars :: ProcessConf -> ICal.ICalendar -> LoggingT IO (SmosFile, Bool)
processCalendars pc@ProcessConf {..} cals = do
  utcEventTups <-
    forM cals $ \cal -> do
      errOrUTCEvents <- runConformLenientLog $ processCalendar pc cal
      case errOrUTCEvents of
        Nothing -> pure (S.empty, False)
        Just utcEvents -> pure (utcEvents, True)
  let fine = all snd utcEventTups
  events <- liftIO $ resolveUTCEvents $ S.unions $ map fst utcEventTups
  let filtered = filterEventsSet processConfStart processConfLimit events
  pure (renderAllEvents filtered, fine)

processCalendar :: ProcessConf -> ICal.Calendar -> ICal.Resolv (Set UTCEvents)
processCalendar ProcessConf {..} cal = do
  let unRecurringEvents = pickEvents processConfDebug cal
  let timeZones = pickTimeZones cal
  ICal.runR processConfLimit timeZones $ do
    unresolvedEventGroupEvents <- recurRecurringEvents processConfLimit unRecurringEvents
    resolveUnresolvedEvents unresolvedEventGroupEvents

runConformLenientLog :: (Exception ue, Exception fe, Exception w) => ICal.Conform ue fe w a -> LoggingT IO (Maybe a)
runConformLenientLog = logLenientResult . ICal.runConformLenient

logLenientResult :: (Exception ue, Exception fe, Exception w) => Either ue (a, ICal.Notes fe w) -> LoggingT IO (Maybe a)
logLenientResult = \case
  Left err -> do
    logErrorN $
      T.pack $
        unlines
          [ "Could not import ICal because of this error",
            displayException err
          ]
    pure Nothing
  Right (a, ICal.Notes {..}) -> do
    forM_ notesFixableErrors $ \fe -> do
      logWarnN $
        T.pack $
          unlines
            [ "ICal was not conformant, but we guessed something",
              displayException fe
            ]
    forM_ notesWarnings $ \w -> do
      logWarnN $
        T.pack $
          unlines
            [ "ICal imported with warnings",
              displayException w
            ]
    pure (Just a)
