{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

-- [allow:file:CommentBareTodo] Kept as a note, with no issue filed for it.
-- TODO: Most of this module can be refactored out as soon as we can use
-- Data.Time.Calendar's 'DayPeriod' functions.
module Smos.Report.Period where

import Data.Time
import Data.Time.Calendar.WeekDate
import Data.Time.Zones
import Data.Validity
import Data.Validity.Time ()
import GHC.Generics (Generic)
import OptEnvConf
import Smos.Data
import Smos.Report.TimeBlock

-- | A time Period, as specified by a human
data Period
  = PeriodYesterday
  | PeriodToday
  | PeriodTomorrow
  | PeriodLastWeek
  | -- | The 7 days that end in today
    PeriodPastWeek
  | PeriodThisWeek
  | -- | The 7 days that start today
    PeriodComingWeek
  | PeriodNextWeek
  | PeriodLastMonth
  | -- | The 30 days that end in today
    PeriodPastMonth
  | PeriodThisMonth
  | -- | The 30 days that start today
    PeriodComingMonth
  | PeriodNextMonth
  | PeriodLastYear
  | -- | The 365 days that end in today
    PeriodPastYear
  | PeriodThisYear
  | -- | The 365 days that start today
    PeriodComingYear
  | PeriodNextYear
  | PeriodAllTime
  | PeriodBeginOnly !Day
  | PeriodEndOnly !Day
  | PeriodBeginEnd !Day !Day -- If end is before begin, this matches nothing
  deriving (Show, Generic)

instance Validity Period

instance HasParser Period where
  settingsParser =
    choice
      [ parseBeginEnd,
        setting
          [ help "yesterday",
            switch PeriodYesterday,
            long "yesterday"
          ],
        setting
          [ help "today",
            switch PeriodToday,
            long "today"
          ],
        setting
          [ help "tomorrow",
            switch PeriodTomorrow,
            long "tomorrow"
          ],
        setting
          [ help "last week",
            switch PeriodLastWeek,
            long "last-week"
          ],
        setting
          [ help "the past week",
            switch PeriodPastWeek,
            long "past-week"
          ],
        setting
          [ help "this week",
            switch PeriodThisWeek,
            long "this-week"
          ],
        setting
          [ help "the coming week",
            switch PeriodComingWeek,
            long "coming-week"
          ],
        setting
          [ help "next week",
            switch PeriodNextWeek,
            long "next-week"
          ],
        setting
          [ help "last month",
            switch PeriodLastMonth,
            long "last-month"
          ],
        setting
          [ help "the past month",
            switch PeriodPastMonth,
            long "past-month"
          ],
        setting
          [ help "this month",
            switch PeriodThisMonth,
            long "this-month"
          ],
        setting
          [ help "the coming month",
            switch PeriodComingMonth,
            long "coming-month"
          ],
        setting
          [ help "next month",
            switch PeriodNextMonth,
            long "next-month"
          ],
        setting
          [ help "last year",
            switch PeriodLastYear,
            long "last-year"
          ],
        setting
          [ help "the past year",
            switch PeriodPastYear,
            long "past-year"
          ],
        setting
          [ help "this year",
            switch PeriodThisYear,
            long "this-year"
          ],
        setting
          [ help "the coming year",
            switch PeriodComingYear,
            long "coming-year"
          ],
        setting
          [ help "next year",
            switch PeriodNextYear,
            long "next-year"
          ],
        setting
          [ help "all time",
            switch PeriodAllTime,
            long "all-time"
          ]
      ]
    where
      parseBeginEnd :: Parser Period
      parseBeginEnd =
        checkMapEitherForgivable
          ( \case
              (Nothing, Nothing) -> Left "--begin and --end can't both be omitted."
              (Just begin, Nothing) -> Right (PeriodBeginOnly begin)
              (Nothing, Just end) -> Right (PeriodEndOnly end)
              (Just begin, Just end) -> Right (PeriodBeginEnd begin end)
          )
          $ (,)
            <$> optional
              ( setting
                  [ help "start date (inclusive)",
                    option,
                    reader $ maybeReader parseBegin,
                    long "begin",
                    metavar "DAY"
                  ]
              )
            <*> optional
              ( setting
                  [ help "end time (inclusive)",
                    option,
                    reader $ maybeReader parseEnd,
                    long "end",
                    metavar "DAY"
                  ]
              )
      parseBegin :: String -> Maybe Day
      parseBegin s = parseLocalDay s
      parseEnd :: String -> Maybe Day
      parseEnd s = addDays 1 <$> parseLocalDay s
      parseLocalDay :: String -> Maybe Day
      parseLocalDay = parseTimeM True defaultTimeLocale "%F"

periodInterval :: Day -> Period -> Interval
periodInterval today = \case
  PeriodYesterday -> dayInterval $ addDays (-1) today
  PeriodToday -> dayInterval today
  PeriodTomorrow -> dayInterval $ addDays 1 today
  PeriodLastWeek ->
    weekInterval $
      let (y, w, _) = toWeekDate today
       in if w == 1 then WeekNumber (pred y) 53 else WeekNumber y (pred w)
  PeriodPastWeek -> Interval (addDays (-7) today) today
  PeriodThisWeek ->
    weekInterval $
      let (y, w, _) = toWeekDate today
       in WeekNumber y w
  PeriodComingWeek -> Interval today (addDays 7 today)
  PeriodNextWeek ->
    weekInterval $
      let (y, w, _) = toWeekDate today
       in if w >= 52 then WeekNumber (succ y) 1 else WeekNumber y (succ w)
  PeriodPastMonth -> Interval (addDays (-30) today) today
  PeriodLastMonth ->
    monthInterval $
      let (y, m, _) = toGregorian today
       in if m == 1 then MonthNumber (pred y) 12 else MonthNumber y (pred m)
  PeriodComingMonth -> Interval today (addDays 30 today)
  PeriodThisMonth ->
    monthInterval $
      let (y, m, _) = toGregorian today
       in MonthNumber y m
  PeriodNextMonth ->
    monthInterval $
      let (y, m, _) = toGregorian today
       in if m >= 12 then MonthNumber (succ y) 1 else MonthNumber y (succ m)
  PeriodLastYear -> yearInterval $ succ $ dayYear today
  PeriodPastYear -> Interval (addDays (-365) today) today
  PeriodThisYear -> yearInterval $ dayYear today
  PeriodComingYear -> Interval today (addDays 365 today)
  PeriodNextYear -> yearInterval $ succ $ dayYear today
  PeriodAllTime -> IntervalEverything
  PeriodBeginOnly begin -> IntervalBeginOnly begin
  PeriodEndOnly end -> IntervalEndOnly end
  PeriodBeginEnd begin end -> Interval begin end

-- | An interval of time.
data Interval
  = -- | Unbounded interval
    IntervalEverything
  | -- | An interval that's only bounded on the begin side
    IntervalBeginOnly !Day
  | -- | An interval that's only bounded on the end side
    IntervalEndOnly !Day
  | -- | Interval bounded on both sides
    -- It is half open, open on the end.
    -- I.e. Interval a b represents [a .. b)
    Interval !Day !Day
  deriving (Show, Eq, Generic)

instance Validity Interval

filterIntervalUTCTime :: TZ -> Interval -> UTCTime -> Bool
filterIntervalUTCTime zone interval ut = filterIntervalLocalTime interval $ utcToLocalTimeTZ zone ut

filterIntervalTimestamp :: Interval -> Timestamp -> Bool
filterIntervalTimestamp interval timestamp = filterIntervalDay interval $ timestampDay timestamp

filterIntervalLocalTime :: Interval -> LocalTime -> Bool
filterIntervalLocalTime interval lt = filterIntervalDay interval (localDay lt)

-- | Check whether a given 'Interval' contains a given 'Day'
filterIntervalDay :: Interval -> Day -> Bool
filterIntervalDay i d = case i of
  IntervalEverything -> True
  IntervalBeginOnly begin -> begin <= d
  IntervalEndOnly end -> d < end
  Interval begin end -> begin <= d && d < end

intervalTuple :: Interval -> (Maybe Day, Maybe Day)
intervalTuple = \case
  IntervalEverything -> (Nothing, Nothing)
  IntervalBeginOnly begin -> (Just begin, Nothing)
  IntervalEndOnly end -> (Nothing, Just end)
  Interval begin end -> (Just begin, Just end)

-- An 'Interval' representing the given 'Year'
yearInterval :: YearNumber -> Interval
yearInterval (YearNumber y) = Interval yearStart nextYearStart
  where
    yearStart :: Day
    yearStart = fromGregorian y 1 1
    nextYearStart :: Day
    nextYearStart = fromGregorian (succ y) 1 1

-- An 'Interval' representing the given 'Month'
monthInterval :: MonthNumber -> Interval
monthInterval MonthNumber {..} = Interval monthStart nextMonthStart
  where
    monthStart :: Day
    monthStart = fromGregorian monthNumberYear monthNumberMonth 1
    nextMonthStart :: Day
    nextMonthStart =
      if monthNumberMonth == 12
        then fromGregorian (succ monthNumberYear) 1 1
        else fromGregorian monthNumberYear (succ monthNumberMonth) 1

-- An 'Interval' representing the given 'Week'
weekInterval :: WeekNumber -> Interval
weekInterval WeekNumber {..} = Interval weekStart nextWeekStart
  where
    weekStart :: Day
    weekStart = fromWeekDate weekNumberYear weekNumberWeek 1
    nextWeekStart :: Day
    nextWeekStart =
      case fromWeekDateValid weekNumberYear (weekNumberWeek + 1) 1 of
        Nothing -> fromWeekDate (succ weekNumberYear) 1 1
        Just d -> d

-- An 'Interval' representing the given 'Day'
dayInterval :: Day -> Interval
dayInterval d = Interval d (addDays 1 d)
