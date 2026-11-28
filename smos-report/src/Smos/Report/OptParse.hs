{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Report.OptParse where

import Autodocodec
import Control.Applicative
import Control.Arrow
import Data.Aeson (FromJSONKey, ToJSONKey)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Validity
import GHC.Generics (Generic)
import OptEnvConf
import Path
import Smos.Data
import Smos.Directory.OptParse
import Smos.Report.Filter
import Smos.Report.Projection
import Smos.Report.Sorter
import Smos.Report.Time
import Text.Megaparsec (errorBundlePretty)

parseFilterOptions :: Parser EntryFilter
parseFilterOptions =
  let h = help "A filter to filter entries by"
   in foldFilterAnd
        <$> choice
          [ someNonEmpty
              ( setting
                  [ h,
                    option,
                    reader $ eitherReader (left (T.unpack . prettyFilterParseError) . parseEntryFilter . T.pack),
                    short 'f',
                    long "filter",
                    metavar "FILTER"
                  ]
              ),
            setting
              [ h,
                reader $ commaSeparated $ eitherReader (left (T.unpack . prettyFilterParseError) . parseEntryFilter . T.pack),
                env "FILTER",
                metavar "FILTER"
              ],
            setting
              [ h,
                confWith "filter" (singleOrNonEmptyCodec codec)
              ]
          ]

parseFilterArgs :: Parser EntryFilter
parseFilterArgs =
  foldFilterAnd
    <$> someNonEmpty
      ( setting
          [ help "A filter to filter entries by",
            argument,
            reader $ eitherReader (left (T.unpack . prettyFilterParseError) . parseEntryFilter . T.pack),
            metavar "FILTER"
          ]
      )

parseFileFilterArgs :: Parser (Maybe (Filter (Path Rel File)))
parseFileFilterArgs =
  fmap foldFilterOr . NE.nonEmpty
    <$> many
      ( setting
          [ help "A filter to smos files by",
            argument,
            reader $ eitherReader $ left (T.unpack . prettyFilterParseError) . parseProjectFilter . T.pack,
            metavar "FILTER"
          ]
      )

parseProjectFilterArgs :: Parser (Maybe ProjectFilter)
parseProjectFilterArgs =
  fmap foldFilterAnd . NE.nonEmpty
    <$> many
      ( setting
          [ argument,
            reader $ eitherReader (left (T.unpack . prettyFilterParseError) . parseProjectFilter . T.pack),
            metavar "FILTER",
            help "A filter to filter projects by"
          ]
      )

parseSorterOptions :: Parser Sorter
parseSorterOptions =
  let h = help "A sorter to sort entries by"
   in foldl1 SorterAndThen
        <$> choice
          [ someNonEmpty
              ( setting
                  [ h,
                    option,
                    reader $ eitherReader $ (left errorBundlePretty . parseSorter) . T.pack,
                    long "sort",
                    metavar "SORTER"
                  ]
              ),
            setting
              [ h,
                reader $ commaSeparated $ eitherReader $ (left errorBundlePretty . parseSorter) . T.pack,
                env "SORTER",
                metavar "SORTER"
              ],
            -- [check:tag SorterConfigCodec] smos and smos-query read the same
            -- `sorter` configuration keys, so both must accept the same values.
            setting
              [ h,
                confWith "sorter" (singleOrNonEmptyCodec codec)
              ]
          ]

newtype ContextName = ContextName
  { unContextName :: Text
  }
  deriving (Show, Eq, Ord, Generic, FromJSONKey, ToJSONKey)

instance Validity ContextName

instance HasCodec ContextName where
  codec = dimapCodec ContextName unContextName codec

instance HasParser ContextName where
  settingsParser =
    setting
      [ help "The context that you are in",
        argument,
        reader $ ContextName <$> str,
        env "CONTEXT",
        conf "context",
        metavar "CONTEXT"
      ]

data ReportSettings = ReportSettings
  { reportSettingsDirectorySettings :: !DirectorySettings,
    reportSettingsWaitingSettings :: !WaitingReportSettings,
    reportSettingStuckSettings :: !StuckReportSettings,
    reportSettingsWorkSettings :: !WorkReportSettings,
    reportSettingsFreeSettings :: !FreeReportSettings
  }

instance HasParser ReportSettings where
  settingsParser = parseReportSettings

{-# ANN parseReportSettings ("NOCOVER" :: String) #-}
parseReportSettings :: Parser ReportSettings
parseReportSettings = do
  reportSettingsDirectorySettings <- settingsParser
  reportSettingsWaitingSettings <- subSettings "waiting"
  reportSettingStuckSettings <- subSettings "stuck"
  reportSettingsWorkSettings <- subSettings "work"
  reportSettingsFreeSettings <- subSettings "free"
  pure ReportSettings {..}

defaultReportSettings :: ReportSettings
defaultReportSettings =
  ReportSettings
    { reportSettingsDirectorySettings = defaultDirectorySettings,
      reportSettingsWaitingSettings = defaultWaitingReportSettings,
      reportSettingStuckSettings = defaultStuckReportSettings,
      reportSettingsWorkSettings = defaultWorkReportSettings,
      reportSettingsFreeSettings = defaultFreeReportSettings
    }

data WaitingReportSettings = WaitingReportSettings
  { waitingReportSettingsThreshold :: !Time
  }

instance HasParser WaitingReportSettings where
  settingsParser = parseWaitingReportSettings

{-# ANN parseWaitingReportSettings ("NOCOVER" :: String) #-}
parseWaitingReportSettings :: Parser WaitingReportSettings
parseWaitingReportSettings = do
  waitingReportSettingsThreshold <-
    setting
      [ help "waiting report threshold to consider waiting entries 'overdue'",
        reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
        name "threshold",
        metavar "TIME",
        value defaultWaitingThreshold
      ]
  pure WaitingReportSettings {..}

defaultWaitingReportSettings :: WaitingReportSettings
defaultWaitingReportSettings =
  WaitingReportSettings
    { waitingReportSettingsThreshold = defaultWaitingThreshold
    }

defaultWaitingThreshold :: Time
defaultWaitingThreshold = TimeDays 7

data StuckReportSettings = StuckReportSettings
  { stuckReportSettingsThreshold :: !Time
  }

instance HasParser StuckReportSettings where
  settingsParser = parseStuckReportSettings

{-# ANN parseStuckReportSettings ("NOCOVER" :: String) #-}
parseStuckReportSettings :: Parser StuckReportSettings
parseStuckReportSettings = do
  stuckReportSettingsThreshold <-
    setting
      [ help "stuck report threshold to consider stuck projects 'overdue'",
        reader $ eitherReader $ (left errorBundlePretty . parseTime) . T.pack,
        name "threshold",
        metavar "TIME",
        value defaultStuckThreshold
      ]
  pure StuckReportSettings {..}

defaultStuckReportSettings :: StuckReportSettings
defaultStuckReportSettings =
  StuckReportSettings
    { stuckReportSettingsThreshold = defaultStuckThreshold
    }

defaultStuckThreshold :: Time
defaultStuckThreshold = TimeWeeks 3

data WorkReportSettings = WorkReportSettings
  { workReportSettingsBaseFilter :: !(Maybe EntryFilter),
    workReportSettingsChecks :: !(Set EntryFilter),
    workReportSettingsContexts :: !(Map ContextName EntryFilter),
    workReportSettingsTimeProperty :: !(Maybe PropertyName),
    workReportSettingsProjection :: !(NonEmpty Projection),
    workReportSettingsSorter :: !(Maybe Sorter)
  }

instance HasParser WorkReportSettings where
  settingsParser = parseWorkReportSettings

{-# ANN parseWorkReportSettings ("NOCOVER" :: String) #-}
parseWorkReportSettings :: Parser WorkReportSettings
parseWorkReportSettings = do
  workReportSettingsBaseFilter <- parseWorkBaseFilter
  workReportSettingsChecks <- parseWorkChecks
  workReportSettingsContexts <- parseWorkContexts
  workReportSettingsTimeProperty <- parseWorkTimeProperty
  workReportSettingsProjection <- parseProjectionOptions
  -- [check:ref SorterConfigCodec]
  workReportSettingsSorter <-
    optional $
      foldl1 SorterAndThen
        <$> setting
          [ help "The sorter to use to sort the rows",
            reader $ eitherReader $ fmap (:| []) . left errorBundlePretty . parseSorter . T.pack,
            option,
            long "sorter",
            env "SORTER",
            confWith "sorter" (singleOrNonEmptyCodec codec),
            metavar "SORTER"
          ]
  pure WorkReportSettings {..}

defaultWorkReportSettings :: WorkReportSettings
defaultWorkReportSettings =
  WorkReportSettings
    { workReportSettingsBaseFilter = Just defaultWorkBaseFilter,
      workReportSettingsChecks = S.empty,
      workReportSettingsContexts = M.empty,
      workReportSettingsTimeProperty = Nothing,
      workReportSettingsProjection = defaultProjection,
      workReportSettingsSorter = Nothing
    }

parseWorkBaseFilter :: Parser (Maybe EntryFilter)
parseWorkBaseFilter =
  optional $
    setting
      [ help "The base work filter",
        reader $ eitherReader $ left (T.unpack . prettyFilterParseError) . parseEntryFilter . T.pack,
        name "base-filter",
        metavar "FILTER",
        value defaultWorkBaseFilter
      ]

parseWorkContexts :: Parser (Map ContextName EntryFilter)
parseWorkContexts =
  setting
    [ help "Contexts for the work report",
      conf "contexts",
      value M.empty
    ]

parseWorkChecks :: Parser (Set EntryFilter)
parseWorkChecks =
  setting
    [ help "Checks for the work report",
      conf "checks",
      value S.empty
    ]

defaultWorkBaseFilter :: EntryFilter
defaultWorkBaseFilter =
  FilterSnd $
    FilterWithinCursor $
      FilterEntryTodoState $
        FilterMaybe False $
          FilterOr (FilterSub "NEXT") (FilterSub "STARTED")

parseProjectionOptions :: Parser (NonEmpty Projection)
parseProjectionOptions =
  setting
    [ help "The columns in the report",
      reader $ commaSeparated $ eitherReader $ (left errorBundlePretty . parseProjection) . T.pack,
      name "columns",
      metavar "COLUMNS",
      value defaultProjection
    ]

defaultProjection :: NonEmpty Projection
defaultProjection = ProjectionOntoFile :| [ProjectionOntoState, ProjectionOntoHeader]

parseWorkTimeProperty :: Parser (Maybe PropertyName)
parseWorkTimeProperty =
  optional $
    setting
      [ help "The property to use to filter by time",
        reader $ eitherReader $ (left renderValidationChains . parsePropertyName) . T.pack,
        name "time-filter",
        metavar "PROPERTY_NAME"
      ]

data FreeReportSettings = FreeReportSettings
  { freeReportSettingsEarliestTimeOfDay :: !(Maybe TimeOfDay),
    freeReportSettingsLatestTimeOfDay :: !(Maybe TimeOfDay)
  }

instance HasParser FreeReportSettings where
  settingsParser = parseFreeReportSettings

{-# ANN parseFreeReportSettings ("NOCOVER" :: String) #-}
parseFreeReportSettings :: Parser FreeReportSettings
parseFreeReportSettings = do
  freeReportSettingsEarliestTimeOfDay <-
    optional $
      setting
        [ help "the earliest time of day to consider free",
          reader $ maybeReader $ parseTimeM True defaultTimeLocale "%H:%M",
          name "earliest",
          metavar "TIME_OF_DAY"
        ]
  freeReportSettingsLatestTimeOfDay <-
    optional $
      setting
        [ help "the latest time of day to consider free",
          reader $ maybeReader $ parseTimeM True defaultTimeLocale "%H:%M",
          name "latest",
          metavar "TIME_OF_DAY"
        ]
  pure FreeReportSettings {..}

defaultFreeReportSettings :: FreeReportSettings
defaultFreeReportSettings =
  FreeReportSettings
    { freeReportSettingsEarliestTimeOfDay = Just defaultEarliestFreeTimeOfDay,
      freeReportSettingsLatestTimeOfDay = Just defaultLatestFreeTimeOfDay
    }

defaultEarliestFreeTimeOfDay :: TimeOfDay
defaultEarliestFreeTimeOfDay = TimeOfDay 08 00 00

defaultLatestFreeTimeOfDay :: TimeOfDay
defaultLatestFreeTimeOfDay = TimeOfDay 22 00 00
