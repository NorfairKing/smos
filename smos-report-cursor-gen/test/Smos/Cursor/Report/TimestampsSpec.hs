{-# LANGUAGE TypeApplications #-}

module Smos.Cursor.Report.TimestampsSpec (spec) where

import Smos.Cursor.Report.Timestamps
import Smos.Cursor.Report.Timestamps.Gen ()
import Smos.Directory.Archive.Gen ()
import Smos.Directory.ShouldPrint
import Smos.Directory.TestUtils
import Smos.Report.Filter.Gen ()
import Smos.Report.Period.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @TimestampsReportCursor
  genValidSpec @TimestampsEntryCursor
  describe "timestampsReportCursorNext" $ it "produces valid cursors" $ producesValid timestampsReportCursorNext
  describe "timestampsReportCursorPrev" $ it "produces valid cursors" $ producesValid timestampsReportCursorPrev
  describe "timestampsReportCursorFirst" $ it "produces valid cursors" $ producesValid timestampsReportCursorFirst
  describe "timestampsReportCursorLast" $ it "produces valid cursors" $ producesValid timestampsReportCursorLast
  describe "timestampsReportCursorSelectReport" $ it "produces valid cursors" $ producesValid timestampsReportCursorSelectReport
  describe "timestampsReportCursorSelectFilter" $ it "produces valid cursors" $ producesValid timestampsReportCursorSelectFilter
  describe "timestampsReportCursorInsert" $ it "produces valid cursors" $ producesValid2 timestampsReportCursorInsert
  describe "timestampsReportCursorAppend" $ it "produces valid cursors" $ producesValid2 timestampsReportCursorAppend
  describe "timestampsReportCursorRemove" $ it "produces valid cursors" $ producesValid timestampsReportCursorRemove
  describe "timestampsReportCursorDelete" $ it "produces valid cursors" $ producesValid timestampsReportCursorDelete
  -- Does not hold because of the validity constraint:
  -- describe "timestampsReportCursorEntryReportCursorL" $ lensSpec timestampsReportCursorEntryReportCursorL

  describe "makeTimestampsEntryCursor" $ it "produces valid cursors" $ producesValid2 makeTimestampsEntryCursor
  modifyMaxSuccess (`div` 10) $
    describe "produceTimestampsReportCursor" $
      it "produces valid reports for interesting stores" $
        forAllValid $ \ha ->
          forAllValid $ \now ->
            forAllValid $ \period ->
              forAllValid $ \mf ->
                withInterestingStore $ \dc -> do
                  wrc <- produceTimestampsReportCursor now period mf ha ShouldPrintDont dc
                  shouldBeValid wrc
