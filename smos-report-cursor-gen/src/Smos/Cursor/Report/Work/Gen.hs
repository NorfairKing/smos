{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Cursor.Report.Work.Gen where

import Cursor.Forest.Gen ()
import Cursor.Map.Gen ()
import Cursor.Text.Gen ()
import Data.GenValidity
import Data.GenValidity.Path ()
import Data.Maybe
import Smos.Cursor.Report.Entry
import Smos.Cursor.Report.Entry.Gen
import Smos.Cursor.Report.Ongoing
import Smos.Cursor.Report.Ongoing.Gen
import Smos.Cursor.Report.Stuck
import Smos.Cursor.Report.Stuck.Gen
import Smos.Cursor.Report.Timestamps
import Smos.Cursor.Report.Timestamps.Gen
import Smos.Cursor.Report.Waiting
import Smos.Cursor.Report.Waiting.Gen
import Smos.Cursor.Report.Work
import Smos.Data.Gen ()
import Smos.Report.Filter.Gen ()

instance GenValid WorkReportCursor where
  shrinkValid wrc =
    let nextBeginEmpty = [wrc {workReportCursorNextBeginCursor = Nothing} | not $ workReportNextBeginEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionNextBeginSelected]
        checkViolationsEmpty = [wrc {workReportCursorCheckViolations = Nothing} | not $ workReportCheckViolationsEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionCheckViolationsSelected]
        entriesWithoutContextEmpty = [wrc {workReportCursorEntriesWithoutContext = emptyEntryReportCursor} | not $ workReportWithoutContextEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionWithoutContextSelected]
        deadlinesEmpty = [wrc {workReportCursorDeadlinesCursor = emptyTimestampsReportCursor} | not $ workReportDeadlinesEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionDeadlinesSelected]
        ongoingEmpty = [wrc {workReportCursorOngoingEntries = emptyOngoingReportCursor} | not $ workReportOngoingEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionOngoingSelected]
        waitingEmpty = [wrc {workReportCursorOverdueWaiting = emptyWaitingReportCursor} | not $ workReportOverdueWaitingEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionWaitingSelected]
        stuckEmpty = [wrc {workReportCursorOverdueStuck = emptyStuckReportCursor} | not $ workReportOverdueStuckEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionStuckSelected]
        limboEmpty = [wrc {workReportCursorLimboProjects = Nothing} | isJust $ workReportCursorLimboProjects wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionLimboSelected]
        resultsEmpty = [wrc {workReportCursorResultEntries = emptyEntryReportCursor} | not $ workReportResultsEmpty wrc, workReportCursorSelection wrc /= WorkReportCursorSelectionResultsSelected]
        resultsSelected = [wrc {workReportCursorSelection = WorkReportCursorSelectionResultsSelected} | workReportCursorSelection wrc /= WorkReportCursorSelectionResultsSelected]
     in concat
          [ nextBeginEmpty,
            entriesWithoutContextEmpty,
            checkViolationsEmpty,
            deadlinesEmpty,
            ongoingEmpty,
            waitingEmpty,
            stuckEmpty,
            limboEmpty,
            resultsEmpty,
            resultsSelected
          ]

  genValid = do
    wrc@WorkReportCursor {..} <- genValidStructurallyWithoutExtraChecking
    case workReportCursorSelection of
      WorkReportCursorSelectionNextBeginSelected ->
        if workReportNextBeginEmpty wrc
          then do
            nbc <- genValid
            pure $ wrc {workReportCursorNextBeginCursor = Just nbc}
          else pure wrc
      WorkReportCursorSelectionCheckViolationsSelected ->
        if workReportCheckViolationsEmpty wrc
          then do
            mc <- genValid
            pure $ wrc {workReportCursorCheckViolations = Just mc}
          else pure wrc
      WorkReportCursorSelectionWithoutContextSelected ->
        if workReportWithoutContextEmpty wrc
          then do
            erc <- genNonEmptyValidEntryReportCursorWith (\_ _ -> [()]) id genValid
            pure $ wrc {workReportCursorEntriesWithoutContext = erc}
          else pure wrc
      WorkReportCursorSelectionDeadlinesSelected ->
        if workReportDeadlinesEmpty wrc
          then do
            tsrc <- genNonEmptyTimestampsReportCursor
            pure $ wrc {workReportCursorDeadlinesCursor = tsrc}
          else pure wrc
      WorkReportCursorSelectionOngoingSelected ->
        if workReportOngoingEmpty wrc
          then do
            erc <- genNonEmptyOngoingReportCursor
            pure $ wrc {workReportCursorOngoingEntries = erc}
          else pure wrc
      WorkReportCursorSelectionWaitingSelected ->
        if workReportOverdueWaitingEmpty wrc
          then do
            warc <- genNonEmptyWaitingReportCursor
            pure $ wrc {workReportCursorOverdueWaiting = warc}
          else pure wrc
      WorkReportCursorSelectionStuckSelected ->
        if workReportOverdueStuckEmpty wrc
          then do
            neStuckReport <- genNonEmptyStuckReportCursor
            pure $ wrc {workReportCursorOverdueStuck = neStuckReport}
          else pure wrc
      WorkReportCursorSelectionLimboSelected ->
        if isNothing workReportCursorLimboProjects
          then do
            nec <- genValid
            pure $ wrc {workReportCursorLimboProjects = Just nec}
          else pure wrc
      WorkReportCursorSelectionResultsSelected -> pure wrc

instance GenValid WorkReportCursorSelection where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
