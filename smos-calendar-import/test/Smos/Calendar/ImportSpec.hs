{-# LANGUAGE OverloadedStrings #-}

module Smos.Calendar.ImportSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Set as S
import qualified ICal
import Smos.Calendar.Import
import Smos.Calendar.Import.Render
import Smos.Data
import Test.Syd

spec :: Spec
spec = do
  describe "parseCalendarsLenient" $ do
    let calendarWith :: [SB.ByteString] -> SB.ByteString
        calendarWith componentLines =
          SB.intercalate "\r\n" $
            concat
              [ ["BEGIN:VCALENDAR", "PRODID:Example", "VERSION:2.0"],
                componentLines,
                ["END:VCALENDAR", ""]
              ]

    it "reads a calendar without components as no calendars" $
      fst <$> parseCalendarsLenient (calendarWith []) `shouldBe` Right []

    it "refuses a calendar without components next to another calendar" $
      let event = ["BEGIN:VEVENT", "UID:example", "DTSTAMP:20200813T145744Z", "DTSTART:20200803T131500", "END:VEVENT"]
       in fst <$> parseCalendarsLenient (SB.concat [calendarWith event, calendarWith []])
            `shouldBe` Left (ICal.ICalParseErrorCalendar ICal.CalendarParseErrorCalendarWithoutComponents)

  describe "renderAllEvents" $
    it "renders no events as an empty smos file" $
      renderAllEvents S.empty `shouldBe` emptySmosFile
