{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Smos.Query.OptParse
  ( module Smos.Query.OptParse,
    module Smos.Report.Clock.Types,
    module Smos.Report.Agenda.Types,
    module Smos.Directory.ShouldPrint,
  )
where

import Control.Arrow (left)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import OptEnvConf
import Paths_smos_query (version)
import Smos.CLI.Colour
import Smos.CLI.OptParse
import Smos.Data
import Smos.Directory.Archive
import Smos.Directory.OptParse
import Smos.Directory.ShouldPrint
import Smos.Report.Agenda.Types
import Smos.Report.Clock.Types
import Smos.Report.Filter
import Smos.Report.OptParse (ContextName)
import qualified Smos.Report.OptParse as Report
import Smos.Report.Period
import Smos.Report.Projection
import Smos.Report.Report
import Smos.Report.Sorter
import Smos.Report.Time
import Smos.Report.TimeBlock
import Text.Megaparsec (errorBundlePretty)

getInstructions :: IO Instructions
getInstructions =
  runSettingsParser version $
    unlines $
      concat
        [ [ "Smos' query tool",
            ""
          ],
          readDataVersionsHelpMessage
        ]

parseWaitingThresholdOption :: Parser Time
parseWaitingThresholdOption =
  setting
    [ help "The threshold at which to color waiting entries red",
      option,
      reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
      name "threshold",
      metavar "TIME",
      value Report.defaultWaitingThreshold
    ]

parseStuckThresholdOption :: Parser Time
parseStuckThresholdOption =
  setting
    [ help "The threshold at which to color stuck projects red",
      option,
      reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
      name "threshold",
      metavar "TIME",
      value Report.defaultStuckThreshold
    ]

data Instructions
  = Instructions !Dispatch !Settings

instance HasParser Instructions where
  settingsParser =
    withSmosConfig $
      Instructions
        <$> settingsParser
        <*> settingsParser

data Dispatch
  = DispatchEntry !EntrySettings
  | DispatchPreparedReport !PreparedReportSettings
  | DispatchWaiting !WaitingSettings
  | DispatchNext !NextSettings
  | DispatchOngoing !OngoingSettings
  | DispatchClock !ClockSettings
  | DispatchAgenda !AgendaSettings
  | DispatchProjects !ProjectsSettings
  | DispatchStuck !StuckSettings
  | DispatchWork !WorkSettings
  | DispatchFree !FreeSettings
  | DispatchLog !LogSettings
  | DispatchStats !StatsSettings
  | DispatchTags !TagsSettings

instance HasParser Dispatch where
  settingsParser =
    commands
      [ command "entry" "Run a custom report with given filter, sorter, ..." $ DispatchEntry <$> settingsParser,
        command "report" "Run a prepared report" $ DispatchPreparedReport <$> settingsParser,
        command "waiting" "Run the waiting report" $ DispatchWaiting <$> settingsParser,
        command "next" "Run the next actions report" $ DispatchNext <$> settingsParser,
        command "ongoing" "Show ongoing entries" $ DispatchOngoing <$> settingsParser,
        command "clock" "Run the clock report" $ DispatchClock <$> settingsParser,
        command "agenda" "Show timestamps in an agenda" $ DispatchAgenda <$> settingsParser,
        command "projects" "Run the projects overview" $ DispatchProjects <$> settingsParser,
        command "stuck" "Run the stuck projects report" $ DispatchStuck <$> settingsParser,
        command "work" "Run the work report" $ DispatchWork <$> settingsParser,
        command "free" "Find a free slot for a meeting" $ DispatchFree <$> settingsParser,
        command "log" "Show a log of what has happened" $ DispatchLog <$> settingsParser,
        command "stats" "Show statitistics about entries being changed" $ DispatchStats <$> settingsParser,
        command "tags" "List all the tags that are in use" $ DispatchTags <$> settingsParser
      ]

data EntrySettings = EntrySettings
  { entrySettingsFilter :: !(Maybe EntryFilter),
    entrySettingsProjection :: !(NonEmpty Projection),
    entrySettingsSorter :: !(Maybe Sorter),
    entrySettingsHideArchive :: !HideArchive,
    entrySettingsOutputFormat :: !OutputFormat
  }

instance HasParser EntrySettings where
  settingsParser = parseEntrySettings

{-# ANN parseEntrySettings ("NOCOVER" :: String) #-}
parseEntrySettings :: OptEnvConf.Parser EntrySettings
parseEntrySettings = subEnv_ "entry" $
  subConfig_ "entry" $ do
    entrySettingsFilter <- optional Report.parseFilterArgs
    entrySettingsProjection <- Report.parseProjectionOptions
    entrySettingsSorter <- optional Report.parseSorterOptions
    entrySettingsHideArchive <- withDefault HideArchive settingsParser
    entrySettingsOutputFormat <- settingsParser
    pure EntrySettings {..}

data PreparedReportSettings = PreparedReportSettings
  { preparedReportSettingsName :: !(Maybe Text),
    preparedReportSettingsAvailableReports :: !(Map Text PreparedReport),
    preparedReportSettingsOutputFormat :: !OutputFormat
  }

instance HasParser PreparedReportSettings where
  settingsParser = parsePreparedReportSettings

{-# ANN parsePreparedReportSettings ("NOCOVER" :: String) #-}
parsePreparedReportSettings :: OptEnvConf.Parser PreparedReportSettings
parsePreparedReportSettings = subEnv_ "report" $
  subConfig_ "report" $ do
    preparedReportSettingsName <-
      optional $
        setting
          [ help "name of the report",
            argument,
            reader str,
            metavar "NAME"
          ]
    preparedReportSettingsAvailableReports <-
      setting
        [ help "available reports",
          conf "reports",
          value M.empty
        ]
    preparedReportSettingsOutputFormat <- settingsParser
    pure PreparedReportSettings {..}

data WaitingSettings = WaitingSettings
  { waitingSettingsFilter :: !(Maybe EntryFilter),
    waitingSettingsHideArchive :: !HideArchive,
    waitingSettingsThreshold :: !Time
  }

instance HasParser WaitingSettings where
  settingsParser = parseWaitingSettings

{-# ANN parseWaitingSettings ("NOCOVER" :: String) #-}
parseWaitingSettings :: OptEnvConf.Parser WaitingSettings
parseWaitingSettings = subEnv_ "waiting" $
  subConfig_ "waiting" $ do
    waitingSettingsFilter <- optional Report.parseFilterArgs
    waitingSettingsHideArchive <- withDefault HideArchive settingsParser
    waitingSettingsThreshold <- parseWaitingThresholdOption
    pure WaitingSettings {..}

data NextSettings = NextSettings
  { nextSettingsFilter :: !(Maybe EntryFilter),
    nextSettingsHideArchive :: !HideArchive
  }

instance HasParser NextSettings where
  settingsParser = parseNextSettings

{-# ANN parseNextSettings ("NOCOVER" :: String) #-}
parseNextSettings :: OptEnvConf.Parser NextSettings
parseNextSettings = subEnv_ "next" $
  subConfig_ "next" $ do
    nextSettingsFilter <- optional Report.parseFilterArgs
    nextSettingsHideArchive <- withDefault HideArchive settingsParser
    pure NextSettings {..}

data OngoingSettings = OngoingSettings
  { ongoingSettingsFilter :: !(Maybe EntryFilter),
    ongoingSettingsHideArchive :: !HideArchive
  }

instance HasParser OngoingSettings where
  settingsParser = parseOngoingSettings

{-# ANN parseOngoingSettings ("NOCOVER" :: String) #-}
parseOngoingSettings :: OptEnvConf.Parser OngoingSettings
parseOngoingSettings = subEnv_ "ongoing" $
  subConfig_ "ongoing" $ do
    ongoingSettingsFilter <- optional Report.parseFilterArgs
    ongoingSettingsHideArchive <- withDefault HideArchive settingsParser
    pure OngoingSettings {..}

data ClockSettings = ClockSettings
  { clockSettingsFilter :: !(Maybe EntryFilter),
    clockSettingsPeriod :: !Period,
    clockSettingsBlock :: !TimeBlock,
    clockSettingsOutputFormat :: !OutputFormat,
    clockSettingsFormat :: !ClockFormat,
    clockSettingsReportStyle :: !ClockReportStyle,
    clockSettingsHideArchive :: !HideArchive
  }

instance HasParser ClockSettings where
  settingsParser = parseClockSettings

{-# ANN parseClockSettings ("NOCOVER" :: String) #-}
parseClockSettings :: OptEnvConf.Parser ClockSettings
parseClockSettings = subEnv_ "clock" $
  subConfig_ "clock" $ do
    clockSettingsFilter <- optional Report.parseFilterArgs
    clockSettingsPeriod <- withDefault PeriodAllTime settingsParser
    clockSettingsBlock <- withDefault TimeBlockOne settingsParser
    clockSettingsOutputFormat <- settingsParser
    clockSettingsFormat <- settingsParser
    clockSettingsReportStyle <- settingsParser
    clockSettingsHideArchive <- withDefault HideArchiveDon't settingsParser
    pure ClockSettings {..}

data AgendaSettings = AgendaSettings
  { agendaSettingsFilter :: !(Maybe EntryFilter),
    agendaSettingsHistoricity :: !AgendaHistoricity,
    agendaSettingsBlock :: !TimeBlock,
    agendaSettingsHideArchive :: !HideArchive,
    agendaSettingsPeriod :: !Period
  }

instance HasParser AgendaSettings where
  settingsParser = parseAgendaSettings

{-# ANN parseAgendaSettings ("NOCOVER" :: String) #-}
parseAgendaSettings :: OptEnvConf.Parser AgendaSettings
parseAgendaSettings =
  subEnv_ "agenda" $
    subConfig_ "agenda" $
      ( do
          agendaSettingsFilter <- optional Report.parseFilterArgs
          agendaSettingsHistoricity <- settingsParser
          agendaSettingsHideArchive <- withDefault HideArchive settingsParser
          pure $ \(agendaSettingsPeriod, agendaSettingsBlock) ->
            AgendaSettings {..}
      )
        <*> fmap
          ( \(period, mBlock) ->
              -- See Note [Agenda command defaults]
              let defaultBlock = case period of
                    PeriodAllTime -> TimeBlockOne
                    PeriodLastYear -> TimeBlockMonth
                    PeriodThisYear -> TimeBlockMonth
                    PeriodNextYear -> TimeBlockMonth
                    PeriodLastMonth -> TimeBlockWeek
                    PeriodThisMonth -> TimeBlockWeek
                    PeriodNextMonth -> TimeBlockWeek
                    PeriodLastWeek -> TimeBlockDay
                    PeriodThisWeek -> TimeBlockDay
                    PeriodNextWeek -> TimeBlockDay
                    PeriodYesterday {} -> TimeBlockOne
                    PeriodToday {} -> TimeBlockOne
                    PeriodTomorrow {} -> TimeBlockOne
                    PeriodBeginOnly {} -> TimeBlockOne
                    PeriodEndOnly {} -> TimeBlockOne
                    PeriodBeginEnd {} -> TimeBlockOne
                    PeriodPastWeek {} -> TimeBlockOne
                    PeriodComingWeek {} -> TimeBlockOne
                    PeriodPastMonth {} -> TimeBlockOne
                    PeriodComingMonth {} -> TimeBlockOne
                    PeriodPastYear {} -> TimeBlockOne
                    PeriodComingYear {} -> TimeBlockOne
               in (period, fromMaybe defaultBlock mBlock)
          )
          ( (,)
              -- Note [Agenda command defaults]
              -- The default here is 'AllTime' for good reason.
              --
              -- You may think that 'Today' is a better default because smos-calendar-import fills up
              -- your agenda too much for it to be useful.
              --
              -- However, as a beginner you want to be able to run smos-query agenda to see your
              -- SCHEDULED and DEADLINE timestamps in the near future.
              -- By the time users figure out how to use smos-calendar-import, they will probably
              -- either already use "smos-query work" or have an alias for 'smos-query agenda --today'
              -- if they need it.
              <$> withShownDefault (const "all") PeriodAllTime settingsParser
              <*> optional settingsParser
          )

data ProjectsSettings = ProjectsSettings
  { projectsSettingsFilter :: !(Maybe ProjectFilter)
  }

instance HasParser ProjectsSettings where
  settingsParser = parseProjectsSettings

{-# ANN parseProjectsSettings ("NOCOVER" :: String) #-}
parseProjectsSettings :: OptEnvConf.Parser ProjectsSettings
parseProjectsSettings = subEnv_ "projects" $
  subConfig_ "projects" $ do
    projectsSettingsFilter <- Report.parseProjectFilterArgs
    pure ProjectsSettings {..}

data StuckSettings = StuckSettings
  { stuckSettingsFilter :: !(Maybe ProjectFilter),
    stuckSettingsThreshold :: !Time
  }

instance HasParser StuckSettings where
  settingsParser = parseStuckSettings

{-# ANN parseStuckSettings ("NOCOVER" :: String) #-}
parseStuckSettings :: OptEnvConf.Parser StuckSettings
parseStuckSettings = subEnv_ "stuck" $
  subConfig_ "stuck" $ do
    stuckSettingsFilter <- Report.parseProjectFilterArgs
    stuckSettingsThreshold <- parseStuckThresholdOption
    pure StuckSettings {..}

data WorkSettings = WorkSettings
  { workSettingsContext :: !(Maybe ContextName),
    workSettingsContexts :: !(Map ContextName EntryFilter),
    workSettingsChecks :: !(Set EntryFilter),
    workSettingsTime :: !(Maybe Time),
    workSettingsTimeProperty :: !(Maybe PropertyName),
    workSettingsBaseFilter :: !(Maybe EntryFilter),
    workSettingsFilter :: !(Maybe EntryFilter),
    workSettingsProjection :: !(NonEmpty Projection),
    workSettingsSorter :: !(Maybe Sorter),
    workSettingsHideArchive :: !HideArchive,
    workSettingsWaitingThreshold :: !Time,
    workSettingsStuckThreshold :: !Time
  }

instance HasParser WorkSettings where
  settingsParser = parseWorkSettings

{-# ANN parseWorkSettings ("NOCOVER" :: String) #-}
parseWorkSettings :: OptEnvConf.Parser WorkSettings
parseWorkSettings = do
  let sub = subEnv_ "work" . subConfig_ "work"
  workSettingsContext <- sub $ optional settingsParser
  workSettingsContexts <- sub Report.parseWorkContexts
  workSettingsChecks <- sub Report.parseWorkChecks
  workSettingsTime <- sub $ optional settingsParser
  workSettingsTimeProperty <- sub Report.parseWorkTimeProperty
  workSettingsBaseFilter <- sub Report.parseWorkBaseFilter
  workSettingsFilter <- sub $ optional Report.parseFilterOptions
  workSettingsProjection <- sub Report.parseProjectionOptions
  workSettingsSorter <- sub $ optional Report.parseSorterOptions
  workSettingsHideArchive <- sub $ withDefault HideArchive settingsParser
  workSettingsWaitingThreshold <- subAll "waiting" parseWaitingThresholdOption
  workSettingsStuckThreshold <- subAll "stuck" parseStuckThresholdOption
  pure WorkSettings {..}

data FreeSettings = FreeSettings
  { freeSettingsPeriod :: !Period,
    freeSettingsMinimumTime :: !(Maybe Time),
    freeSettingsHideArchive :: !HideArchive,
    freeSettingsEarliestTimeOfDay :: !(Maybe TimeOfDay),
    freeSettingsLatestTimeOfDay :: !(Maybe TimeOfDay)
  }

instance HasParser FreeSettings where
  settingsParser = parseFreeSettings

{-# ANN parseFreeSettings ("NOCOVER" :: String) #-}
parseFreeSettings :: OptEnvConf.Parser FreeSettings
parseFreeSettings = subEnv_ "free" $
  subConfig_ "free" $ do
    freeSettingsPeriod <- withDefault PeriodComingWeek settingsParser
    freeSettingsMinimumTime <-
      optional $
        setting
          [ help "Minimum amount of free time to show a free time slot",
            argument,
            reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
            metavar "TIME"
          ]
    freeSettingsHideArchive <- withDefault HideArchive settingsParser
    freeSettingsEarliestTimeOfDay <-
      optional $
        setting
          [ help "Earliest time of day",
            option,
            reader $ maybeReader $ parseTimeM True defaultTimeLocale "%H:%M",
            reader auto,
            long "earliest",
            metavar "TIME_OF_DAY"
          ]
    freeSettingsLatestTimeOfDay <-
      optional $
        setting
          [ help "Latest time of day",
            option,
            reader $ maybeReader $ parseTimeM True defaultTimeLocale "%H:%M",
            reader auto,
            long "latest",
            metavar "TIME_OF_DAY"
          ]
    pure FreeSettings {..}

data LogSettings = LogSettings
  { logSettingsFilter :: !(Maybe EntryFilter),
    logSettingsPeriod :: !Period,
    logSettingsBlock :: !TimeBlock,
    logSettingsHideArchive :: !HideArchive
  }

instance HasParser LogSettings where
  settingsParser = parseLogSettings

{-# ANN parseLogSettings ("NOCOVER" :: String) #-}
parseLogSettings :: OptEnvConf.Parser LogSettings
parseLogSettings = subEnv_ "log" $
  subConfig_ "log" $ do
    logSettingsFilter <- optional Report.parseFilterArgs
    logSettingsPeriod <- withDefault PeriodToday settingsParser
    logSettingsBlock <- withDefault TimeBlockDay settingsParser
    logSettingsHideArchive <- withDefault HideArchiveDon't settingsParser
    pure LogSettings {..}

data StatsSettings = StatsSettings
  { statsSettingsPeriod :: !Period
  }

instance HasParser StatsSettings where
  settingsParser = parseStatsSettings

{-# ANN parseStatsSettings ("NOCOVER" :: String) #-}
parseStatsSettings :: OptEnvConf.Parser StatsSettings
parseStatsSettings = subEnv_ "stats" $
  subConfig_ "stats" $ do
    statsSettingsPeriod <- withDefault PeriodAllTime settingsParser
    pure StatsSettings {..}

data TagsSettings = TagsSettings
  { tagsSettingsFilter :: !(Maybe EntryFilter),
    tagsSettingsHideArchive :: !HideArchive
  }

instance HasParser TagsSettings where
  settingsParser = parseTagsSettings

{-# ANN parseTagsSettings ("NOCOVER" :: String) #-}
parseTagsSettings :: OptEnvConf.Parser TagsSettings
parseTagsSettings = subEnv_ "tags" $
  subConfig_ "tags" $ do
    tagsSettingsFilter <- optional Report.parseFilterArgs
    tagsSettingsHideArchive <- withDefault HideArchive settingsParser
    pure TagsSettings {..}

data OutputFormat
  = OutputFormatPretty
  | OutputFormatYaml
  | OutputFormatJSON
  | OutputFormatJSONPretty

instance HasParser OutputFormat where
  settingsParser =
    withShownDefault (const "pretty") OutputFormatPretty $
      choice
        [ setting
            [ help "pretty text",
              switch OutputFormatPretty,
              long "pretty"
            ],
          setting
            [ help "Yaml",
              switch OutputFormatYaml,
              long "yaml"
            ],
          setting
            [ help "single-line JSON",
              switch OutputFormatJSON,
              long "json"
            ],
          setting
            [ help "pretty JSON",
              switch OutputFormatJSONPretty,
              long "pretty-json"
            ]
        ]

data Settings = Settings
  { settingsDirectorySettings :: !DirectorySettings,
    settingsColourSettings :: !ColourSettings
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = do
  settingsDirectorySettings <- settingsParser
  settingsColourSettings <- settingsParser
  pure Settings {..}
