{-# LANGUAGE TypeApplications #-}

module Smos.Report.StatsSpec (spec) where

import Smos.Report.Stats
import Smos.Report.Stats.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ProjectStatsReport
  monoidSpec @ProjectStatsReport
  genValidSpec @StateStatsReport
  monoidSpec @StateStatsReport
