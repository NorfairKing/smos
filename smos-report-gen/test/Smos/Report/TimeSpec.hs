{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Report.TimeSpec
  ( spec,
  )
where

import Cursor.Forest.Gen ()
import Data.Text (Text, pack)
import Smos.Report.Time
import Smos.Report.Time.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson
import Text.Megaparsec

spec :: Spec
spec = do
  let parsesValid :: (Show a, Validity a) => P a -> Text -> Expectation
      parsesValid p s =
        case parse (p <* eof) "test input" s of
          Left _ -> pure ()
          Right out -> shouldBeValid out
  let parsesValidSpec :: (Show a, Validity a) => P a -> Spec
      parsesValidSpec p = it "only parses valid values" $ forAllValid $ parsesValid p
  let parseJust :: (Show a, Eq a) => P a -> Text -> a -> Expectation
      parseJust p s res =
        case parse (p <* eof) "test input" s of
          Left err ->
            expectationFailure $
              unlines ["P failed on input", show s, "with error", errorBundlePretty err]
          Right out -> out `shouldBe` res
  eqSpec @Time
  ordSpec @Time
  genValidSpec @Time
  jsonSpec @Time
  describe "timeP" $ do
    parsesValidSpec timeP
    it "parses is correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "s"]) (TimeSeconds i)
    it "parses i sec correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " sec"]) (TimeSeconds i)
    it "parses i secs correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " secs"]) (TimeSeconds i)
    it "parses i second correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " second"]) (TimeSeconds i)
    it "parses i seconds correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " seconds"]) (TimeSeconds i)
    it "parses im correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "m"]) (TimeMinutes i)
    it "parses i min correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " min"]) (TimeMinutes i)
    it "parses i mins correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " mins"]) (TimeMinutes i)
    it "parses i minute correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " minute"]) (TimeMinutes i)
    it "parses i minutes correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " minutes"]) (TimeMinutes i)
    it "parses ih correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "h"]) (TimeHours i)
    it "parses i hr correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " hr"]) (TimeHours i)
    it "parses i hrs correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " hrs"]) (TimeHours i)
    it "parses i hour correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " hour"]) (TimeHours i)
    it "parses i hours correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " hours"]) (TimeHours i)
    it "parses id correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "d"]) (TimeDays i)
    it "parses i day correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " day"]) (TimeDays i)
    it "parses i days correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " days"]) (TimeDays i)
    it "parses iw correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "w"]) (TimeWeeks i)
    it "parses i wk correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " wk"]) (TimeWeeks i)
    it "parses i wks correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " wks"]) (TimeWeeks i)
    it "parses i week correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " week"]) (TimeWeeks i)
    it "parses i weeks correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " weeks"]) (TimeWeeks i)
    it "parses imo correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "mo"]) (TimeMonths i)
    it "parses i mos correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " mos"]) (TimeMonths i)
    it "parses i month correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " month"]) (TimeMonths i)
    it "parses i months correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " months"]) (TimeMonths i)
    it "parses iy correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, "y"]) (TimeYears i)
    it "parses i ys correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " ys"]) (TimeYears i)
    it "parses i year correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " year"]) (TimeYears i)
    it "parses i years correctly" $
      forAllValid $
        \i -> parseJust timeP (pack $ concat [show i, " years"]) (TimeYears i)
  describe "renderTime" $ do
    it "produces valid texts" $ producesValid renderTime
    it "renders times that parse to the same" $ forAllValid $ \s -> parseJust timeP (renderTime s) s
  describe "renderTimeShort" $ do
    it "produces valid texts" $ producesValid renderTimeShort
    it "renders times that parse to the same" $ forAllValid $ \s -> parseJust timeP (renderTimeShort s) s
