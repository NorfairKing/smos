{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Scheduler.Schedule.Gen where

import Data.GenValidity.Path ()
import qualified Data.List.NonEmpty as NE
import Smos.Scheduler.Render.Gen ()
import Smos.Scheduler.Schedule
import System.Cron as Cron
import Test.QuickCheck
import Test.Syd.Validity

instance GenValid ScheduleItem where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DestinationPathTemplate where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid ScheduleTemplate where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid EntryTemplate where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid TimestampTemplate where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Recurrence where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CronSchedule where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance Validity Cron.MinuteSpec where
  validate x =
    mconcat
      [ genericValidate x,
        decorate "minuteSpec" $ validateCronFieldWithin 0 59 $ minuteSpec x
      ]

instance GenValid Cron.MinuteSpec where
  genValid = genValid `suchThatMap` mkMinuteSpec

instance Validity Cron.HourSpec where
  validate x =
    mconcat
      [ genericValidate x,
        decorate "hourSpec" $ validateCronFieldWithin 0 23 $ hourSpec x
      ]

instance GenValid Cron.HourSpec where
  genValid = genValid `suchThatMap` mkHourSpec

instance Validity Cron.DayOfMonthSpec where
  validate x =
    mconcat
      [ genericValidate x,
        decorate "dayOfMonthSpec" $ validateCronFieldWithin 1 31 $ dayOfMonthSpec x
      ]

instance GenValid Cron.DayOfMonthSpec where
  genValid = genValid `suchThatMap` mkDayOfMonthSpec

instance Validity Cron.MonthSpec where
  validate x =
    mconcat
      [ genericValidate x,
        decorate "monthSpec" $ validateCronFieldWithin 1 12 $ monthSpec x
      ]

instance GenValid Cron.MonthSpec where
  genValid = genValid `suchThatMap` mkMonthSpec

instance Validity Cron.DayOfWeekSpec where
  validate x =
    mconcat
      [ genericValidate x,
        decorate "dayOfWeekSpec" $ validateCronFieldWithin 0 7 $ dayOfWeekSpec x
      ]

instance GenValid Cron.DayOfWeekSpec where
  genValid = genValid `suchThatMap` mkDayOfWeekSpec

-- | Whether every value a field names lies between the bounds, both inclusive.
--
-- Which bounds apply depends on which part of a schedule the field is in, so
-- this belongs to the specs rather than to the field.
validateCronFieldWithin :: Int -> Int -> CronField -> Validation
validateCronFieldWithin lo hi = \case
  Field bf -> validateBaseFieldWithin lo hi bf
  ListField bfs -> decorateList (NE.toList bfs) (validateBaseFieldWithin lo hi)
  StepField' sf ->
    mconcat
      [ decorate "sfField" $ validateBaseFieldWithin lo hi $ sfField sf,
        declare "The stepping is within bounds" $ lo <= sfStepping sf && sfStepping sf <= hi
      ]

validateBaseFieldWithin :: Int -> Int -> BaseField -> Validation
validateBaseFieldWithin lo hi = \case
  Star -> valid
  SpecificField' sf ->
    declare "The specific value is within bounds" $ lo <= specificField sf && specificField sf <= hi
  RangeField' rf ->
    mconcat
      [ declare "The range begins within bounds" $ lo <= rfBegin rf && rfBegin rf <= hi,
        declare "The range ends within bounds" $ lo <= rfEnd rf && rfEnd rf <= hi
      ]

instance Validity CronField

instance GenValid CronField where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance Validity Cron.BaseField

instance GenValid Cron.BaseField where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance Validity Cron.StepField where
  validate x =
    mconcat
      [ genericValidate x,
        declare "The stepping is positive" $ sfStepping x > 0
      ]

instance GenValid Cron.StepField where
  genValid = ((,) <$> genValid <*> genValid) `suchThatMap` uncurry mkStepField

instance Validity Cron.SpecificField where
  validate x =
    mconcat
      [ genericValidate x,
        declare "The value is not negative" $ specificField x >= 0
      ]

instance GenValid Cron.SpecificField where
  genValid = genValid `suchThatMap` mkSpecificField

instance Validity Cron.RangeField where
  validate x =
    mconcat
      [ genericValidate x,
        declare "The range does not end before it begins" $ rfBegin x <= rfEnd x
      ]

instance GenValid Cron.RangeField where
  genValid = ((,) <$> genValid <*> genValid) `suchThatMap` uncurry mkRangeField
