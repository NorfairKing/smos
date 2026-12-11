{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Report.AgendaSpec (spec) where

import qualified Data.Aeson as JSON
import Data.Time
import Path
import Smos.Data
import Smos.Directory.Archive.Gen ()
import Smos.Directory.ShouldPrint
import Smos.Directory.TestUtils
import Smos.Report.Agenda
import Smos.Report.Agenda.Gen ()
import Smos.Report.Agenda.Types
import Smos.Report.Filter.Gen ()
import Smos.Report.TimeBlock
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  genValidSpec @AgendaHistoricity
  genValidSpec @AgendaEntry
  jsonSpec @AgendaEntry
  genValidSpec @AgendaTodayReport
  jsonSpec @AgendaTodayReport
  genValidSpec @AgendaReport
  jsonSpec @AgendaReport
  describe "AgendaReport" $
    it "encodes to the same bytes as before" $
      pureGoldenLazyByteStringFile "test_resources/agenda-report.json" $
        JSON.encode
          AgendaReport
            { agendaReportPast =
                [ Block
                    { blockTitle = "2021-04-20",
                      blockEntries =
                        [ AgendaEntry
                            { agendaEntryFilePath = [relfile|projects/a.smos|],
                              agendaEntryHeader = Header "Past entry",
                              agendaEntryTodoState = Just (TodoState "DONE"),
                              agendaEntryTimestampName = TimestampName "DEADLINE",
                              agendaEntryTimestamp = TimestampDay (fromGregorian 2021 04 20)
                            }
                        ]
                    }
                ],
              agendaReportPresent =
                AgendaTodayReport
                  { unAgendaTodayReport =
                      [ AgendaEntry
                          { agendaEntryFilePath = [relfile|b.smos|],
                            agendaEntryHeader = Header "Present entry",
                            agendaEntryTodoState = Nothing,
                            agendaEntryTimestampName = TimestampName "SCHEDULED",
                            agendaEntryTimestamp = TimestampLocalTime (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 7 20 0))
                          }
                      ]
                  },
              agendaReportFuture =
                [ Block
                    { blockTitle = "2021-04-28",
                      blockEntries =
                        [ AgendaEntry
                            { agendaEntryFilePath = [relfile|c.smos|],
                              agendaEntryHeader = Header "Future entry",
                              agendaEntryTodoState = Just (TodoState "TODO"),
                              agendaEntryTimestampName = TimestampName "BEGIN",
                              agendaEntryTimestamp = TimestampDay (fromGregorian 2021 04 28)
                            }
                        ]
                    }
                ]
            }
  describe "makeAgendaReport" $ do
    it "produces valid reports" $
      forAllValid $ \zt ->
        forAllValid $ \p ->
          forAllValid $ \tb ->
            forAllValid $ \aes ->
              shouldBeValid $ makeAgendaReport zt p tb aes
  modifyMaxSuccess (`div` 10) $
    describe "produceAgendaReport" $
      it "produces valid reports" $
        forAllValid $ \zt ->
          forAllValid $ \p ->
            forAllValid $ \tb ->
              forAllValid $ \ha ->
                forAllValid $ \ah ->
                  forAllValid $ \mFilter ->
                    withInterestingStore $ \dc -> do
                      ar <- produceAgendaReport zt p tb ha ShouldPrintDont ah mFilter dc
                      shouldBeValid ar
