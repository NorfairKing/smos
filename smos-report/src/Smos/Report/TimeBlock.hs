{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Smos.Report.TimeBlock where

import Autodocodec (Autodocodec (..), HasCodec (..), stringConstCodec)
import Control.DeepSeq
import Data.Aeson
import Data.Function
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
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

-- | The constructor names, which is how this was written before it had a codec.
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

instance (FromJSON a, FromJSON b) => FromJSON (Block a b) where
  parseJSON = withObject "Block" $ \o -> Block <$> o .: "title" <*> o .: "entries"

instance (ToJSON a, ToJSON b) => ToJSON (Block a b) where
  toJSON Block {..} = object ["title" .= blockTitle, "entries" .= blockEntries]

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
    monthFunc :: b -> MonthNumber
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

-- TODO get rid of this once we can use 'Data.Time.Calendar.Month'
-- [allow:CommentBareTodo] Kept as a note, with no issue filed for it.
data MonthNumber = MonthNumber
  { monthNumberYear :: !Integer,
    monthNumberMonth :: !Int
  }
  deriving (Eq, Ord)

instance Enum MonthNumber where
  toEnum i = dayMonth $ ModifiedJulianDay $ toEnum i
  fromEnum MonthNumber {..} =
    fromEnum $ toModifiedJulianDay $ fromGregorian monthNumberYear monthNumberMonth 1

dayMonth :: Day -> MonthNumber
dayMonth =
  ( \(y, mn, _) ->
      MonthNumber
        { monthNumberYear = y,
          monthNumberMonth = mn
        }
  )
    . toGregorian

formatMonthTitle :: MonthNumber -> Text
formatMonthTitle MonthNumber {..} =
  T.pack $ concat [printf "%04d" monthNumberYear, "-", printf "%02d" monthNumberMonth]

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
