{-# LANGUAGE TypeApplications #-}

module Smos.Cursor.Report.StuckSpec (spec) where

import Smos.Cursor.Report.Stuck
import Smos.Cursor.Report.Stuck.Gen ()
import Smos.Directory.Archive.Gen ()
import Smos.Directory.ShouldPrint
import Smos.Directory.TestUtils
import Smos.Report.Filter.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @StuckReportCursor
  describe "stuckReportCursorNext" $ it "produces valid cursors" $ producesValid stuckReportCursorNext
  describe "stuckReportCursorPrev" $ it "produces valid cursors" $ producesValid stuckReportCursorPrev
  describe "stuckReportCursorFirst" $ it "produces valid cursors" $ producesValid stuckReportCursorFirst
  describe "stuckReportCursorLast" $ it "produces valid cursors" $ producesValid stuckReportCursorLast
  -- Does not hold because of the validity constraint
  -- describe "stuckReportCursorNonEmptyCursorL" $ lensSpec stuckReportCursorNonEmptyCursorL
  modifyMaxSuccess (`div` 10) $
    describe "produceStuckReportCursor" $
      it "produces valid reports for interesting stores" $
        forAllValid $ \tz ->
          withInterestingStore $ \dc -> do
            wrc <- produceStuckReportCursor tz ShouldPrintDont dc
            shouldBeValid wrc
