{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Report.Time.Gen where

import Data.GenValidity
import Smos.Data.Gen ()
import Smos.Report.Time

instance GenValid Time where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = \case
    TimeSeconds i -> TimeSeconds <$> shrinkValid i
    TimeMinutes i -> TimeSeconds (60 * i) : (TimeMinutes <$> shrinkValid i)
    TimeHours i -> TimeMinutes (60 * i) : (TimeHours <$> shrinkValid i)
    TimeDays i -> TimeHours (24 * i) : (TimeDays <$> shrinkValid i)
    TimeWeeks i -> TimeDays (7 * i) : (TimeWeeks <$> shrinkValid i)
    TimeMonths i -> TimeDays (30 * i) : (TimeDays <$> shrinkValid i)
    TimeYears i -> TimeMonths (12 * i) : (TimeYears <$> shrinkValid i)
