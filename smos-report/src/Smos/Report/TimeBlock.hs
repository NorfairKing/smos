{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}

module Smos.Report.TimeBlock where

import Autodocodec (Autodocodec (..), HasCodec (..), object, requiredField, stringConstCodec, (.=))
import Control.DeepSeq
import Data.Aeson (FromJSON, ToJSON)
import Data.Function
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Time.Calendar.Month
import Data.Time.Calendar.WeekDate
import Data.Validity
import Data.Yaml.Builder (ToYaml (..))
import qualified Data.Yaml.Builder as Yaml
import GHC.Generics (Generic)
import OptEnvConf
import Text.Printf

data TimeBlock
  = TimeBlockOne
  | TimeBlockYear
  | TimeBlockMonth
  | TimeBlockWeek
  | TimeBlockDay
  deriving (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec TimeBlock)

instance Validity TimeBlock

-- | These strings are part of the API, so they stay the same when the constructors are renamed.
instance HasCodec TimeBlock where
  codec =
    stringConstCodec $
      (TimeBlockOne, "OneBlock")
        :| [ (TimeBlockYear, "YearBlock"),
             (TimeBlockMonth, "MonthBlock"),
             (TimeBlockWeek, "WeekBlock"),
             (TimeBlockDay, "DayBlock")
           ]

instance HasParser TimeBlock where
  settingsParser =
    choice
      [ setting [help "blocks of one day", switch TimeBlockDay, long "day-block"],
        setting [help "blocks of one week", switch TimeBlockWeek, long "week-block"],
        setting [help "blocks of one month", switch TimeBlockMonth, long "month-block"],
        setting [help "blocks of one year", switch TimeBlockYear, long "year-block"],
        setting [help "a single block", switch TimeBlockOne, long "one-block"]
      ]

data Block a b = Block
  { blockTitle :: !a,
    blockEntries :: ![b]
  }
  deriving (Show, Eq, Generic)

instance (Validity a, Validity b) => Validity (Block a b)

instance (NFData a, NFData b) => NFData (Block a b)

deriving via (Autodocodec (Block a b)) instance (HasCodec a, HasCodec b) => FromJSON (Block a b)

deriving via (Autodocodec (Block a b)) instance (HasCodec a, HasCodec b) => ToJSON (Block a b)

-- | The keys are in alphabetical order so that existing output does not change.
instance (HasCodec a, HasCodec b) => HasCodec (Block a b) where
  codec =
    object "Block" $
      ( \entries title ->
          Block
            { blockTitle = title,
              blockEntries = entries
            }
      )
        <$> requiredField "entries" "the entries in the block" .= blockEntries
        <*> requiredField "title" "the title of the block" .= blockTitle

-- [allow:HsJsonViaAutodocodec] The YAML has always had the title first, while the JSON has its keys sorted, and one codec cannot keep both.
instance (ToYaml a, ToYaml b) => ToYaml (Block a b) where
  toYaml Block {..} = Yaml.mapping [("title", toYaml blockTitle), ("entries", toYaml blockEntries)]

mapBlockTitle :: (a -> b) -> Block a c -> Block b c
mapBlockTitle func b = b {blockTitle = func $ blockTitle b}

divideIntoBlocks :: forall b. (b -> Day) -> TimeBlock -> [b] -> [Block Text b]
divideIntoBlocks func tb es =
  case tb of
    TimeBlockOne ->
      [ Block
          { blockTitle = "All Time",
            blockEntries = es
          }
      ]
    TimeBlockYear -> map (mapBlockTitle formatYearTitle) $ divideIntoTitledBlocks yearFunc es
    TimeBlockMonth -> map (mapBlockTitle formatMonthTitle) $ divideIntoTitledBlocks monthFunc es
    TimeBlockWeek -> map (mapBlockTitle formatWeekTitle) $ divideIntoTitledBlocks weekFunc es
    TimeBlockDay -> map (mapBlockTitle formatDayTitle) $ divideIntoTitledBlocks func es
  where
    weekFunc :: b -> WeekNumber
    weekFunc = dayWeek . func
    monthFunc :: b -> Month
    monthFunc = dayMonth . func
    yearFunc :: b -> YearNumber
    yearFunc = dayYear . func

newtype YearNumber = YearNumber {unYearNumber :: Integer}
  deriving stock (Eq, Ord)
  deriving newtype (Enum)

dayYear :: Day -> YearNumber
dayYear = (\(y, _, _) -> YearNumber y) . toGregorian

formatYearTitle :: YearNumber -> Text
formatYearTitle = T.pack . printf "%04d" . unYearNumber

dayMonth :: Day -> Month
dayMonth = dayPeriod

formatMonthTitle :: Month -> Text
formatMonthTitle (YearMonth y m) =
  T.pack $ concat [printf "%04d" y, "-", printf "%02d" m]

data WeekNumber = WeekNumber
  { weekNumberYear :: !Integer,
    weekNumberWeek :: !Int
  }
  deriving (Eq, Ord)

instance Enum WeekNumber where
  toEnum i = dayWeek $ ModifiedJulianDay $ toEnum i
  fromEnum WeekNumber {..} =
    fromEnum $ toModifiedJulianDay $ fromWeekDate weekNumberYear weekNumberWeek 1

dayWeek :: Day -> WeekNumber
dayWeek =
  ( \(y, wn, _) ->
      WeekNumber
        { weekNumberYear = y,
          weekNumberWeek = wn
        }
  )
    . toWeekDate

formatWeekTitle :: WeekNumber -> Text
formatWeekTitle WeekNumber {..} =
  T.pack $ concat [printf "%04d" weekNumberYear, "-W", printf "%02d" weekNumberWeek]

formatDayTitle :: Day -> Text
formatDayTitle = T.pack . formatTime defaultTimeLocale "%F: %A"

divideIntoTitledBlocks :: (Ord t) => (b -> t) -> [b] -> [Block t b]
divideIntoTitledBlocks func =
  sortOn blockTitle . combineBlocksByName . map (turnIntoSingletonBlock func)

turnIntoSingletonBlock :: (b -> t) -> b -> Block t b
turnIntoSingletonBlock func b =
  Block
    { blockTitle = func b,
      blockEntries = [b]
    }

combineBlocksByName :: (Ord a) => [Block a b] -> [Block a b]
combineBlocksByName = map comb . groupBy ((==) `on` blockTitle) . sortOn blockTitle
  where
    comb :: [Block a b] -> Block a b
    comb = \case
      [] -> error "cannot happen due to 'groupBy' above"
      bs@(b : _) ->
        Block
          { blockTitle = blockTitle b,
            blockEntries = concatMap blockEntries bs
          }
