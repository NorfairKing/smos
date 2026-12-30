{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Report.Stats.Gen where

import Data.GenValidity
import Data.GenValidity.Containers ()
import Smos.Data.Gen ()
import Smos.Report.Stats

instance GenValid ProjectStatsReport where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid StateStatsReport where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
