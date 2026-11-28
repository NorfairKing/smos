{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Calendar.Import.UnresolvedEvent.Gen where

import Data.GenValidity
import ICal.Gen ()
import ICal.Recurrence.Gen ()
import Smos.Calendar.Import.Static.Gen ()
import Smos.Calendar.Import.UnresolvedEvent
import Smos.Data.Gen ()

instance GenValid UnresolvedEvents where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid UnresolvedEventGroup where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
