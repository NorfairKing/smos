{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Report.Clock.Types where

import Autodocodec
import Autodocodec.Yaml.Encode
import Data.Aeson (ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time
import Data.Yaml.Builder (ToYaml)
import OptEnvConf
import Path
import Smos.Data
import Smos.Report.TimeBlock

-- Note: the order of these constructors matters
data TemporalClockResolution
  = TemporalClockResolutionSeconds
  | TemporalClockResolutionMinutes
  | TemporalClockResolutionHours
  deriving (Eq, Ord)

instance HasParser TemporalClockResolution where
  settingsParser =
    choice
      [ setting
          [ help "Show clocks in seconds",
            switch TemporalClockResolutionSeconds,
            long "seconds"
          ],
        setting
          [ help "Show clocks in minutes",
            switch TemporalClockResolutionMinutes,
            long "minutes"
          ],
        setting
          [ help "Show clocks in hours",
            switch TemporalClockResolutionHours,
            long "hours"
          ]
      ]

data DecimalClockResolution
  = DecimalClockResolutionHours
  | DecimalClockResolutionQuarter
  | DecimalClockResolutionResolution !Word -- Number of significant digits

instance HasParser DecimalClockResolution where
  settingsParser =
    choice
      [ setting
          [ help "Show clocks in a decimal number of hours",
            switch DecimalClockResolutionHours,
            long "hours"
          ],
        setting
          [ help "Show clocks in a decimal number of quarter hours",
            switch DecimalClockResolutionQuarter,
            long "quarters"
          ],
        setting
          [ help "Show clocks in a decimal manner, with this many decimals",
            option,
            reader $ DecimalClockResolutionResolution <$> auto,
            long "decimals",
            metavar "DIGITS"
          ]
      ]

data ClockFormat
  = ClockFormatTemporal !TemporalClockResolution
  | ClockFormatDecimal !DecimalClockResolution

instance HasParser ClockFormat where
  settingsParser =
    withShownDefault (const "minutes") (ClockFormatTemporal TemporalClockResolutionMinutes) $
      choice
        [ setting
            [ help "Show the clocks with a temporal resolution (hours and minutes)",
              switch (),
              long "temporal"
            ]
            *> (ClockFormatTemporal <$> withShownDefault (const "minutes") TemporalClockResolutionMinutes settingsParser),
          setting
            [ help "Show the clocks with a decimal resolution (hours and tenths of hours)",
              switch (),
              long "decimal"
            ]
            *> (ClockFormatDecimal <$> withShownDefault (const "2") (DecimalClockResolutionResolution 2) settingsParser)
        ]

data ClockReportStyle
  = ClockReportStyleForest
  | ClockReportStyleFlat

instance HasParser ClockReportStyle where
  settingsParser =
    withShownDefault (const "forest") ClockReportStyleForest $
      choice
        [ setting
            [ help "Show the clocks as a forest",
              switch ClockReportStyleForest,
              long "forest"
            ],
          setting
            [ help "Show the clocks line by line",
              switch ClockReportStyleFlat,
              long "flat"
            ]
        ]

type ClockTable = [ClockTableBlock]

type ClockTableBlock = Block Text ClockTableFile

data ClockTableFile = ClockTableFile
  { clockTableFile :: !(Path Rel File),
    clockTableFileForest :: !(Forest ClockTableHeaderEntry)
  }
  deriving (ToJSON) via (Autodocodec ClockTableFile)
  deriving (ToYaml) via (AutodocodecYaml ClockTableFile)

instance HasCodec ClockTableFile where
  codec =
    object "ClockTableFile" $
      ClockTableFile
        <$> requiredField "file" "clock table file" .= clockTableFile
        <*> optionalFieldOrNullWithOmittedDefaultWith "forest" (entryForestCodec "ClockTableHeaderEntry" codec) [] "clock table forest" .= clockTableFileForest

data ClockTableHeaderEntry = ClockTableHeaderEntry
  { clockTableHeaderEntryHeader :: !Header,
    clockTableHeaderEntryTime :: !NominalDiffTime
  }
  deriving stock (Eq)

instance HasCodec ClockTableHeaderEntry where
  codec =
    object "ClockTableHeaderEntry" $
      ClockTableHeaderEntry
        <$> requiredField "header" "header" .= clockTableHeaderEntryHeader
        <*> requiredField "time" "how long was spent on the entry with the given header" .= clockTableHeaderEntryTime

-- Intermediary types
type ClockTimeBlock a = Block a FileTimes

data FileTimes = FileTimes
  { fileTimesClockTimeFile :: !(Path Rel File),
    fileTimesClockTimeForest :: !(TForest HeaderTimes)
  }

data HeaderTimes f = HeaderTimes
  { headerTimesHeader :: !Header,
    headerTimesEntries :: !(f LogbookEntry)
  }

type TForest a = NonEmpty (TTree a)

data TTree a
  = TTreeLeaf !(a NonEmpty)
  | TTreeBranch !(a []) !(TForest a)
