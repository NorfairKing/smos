{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Report.TimeBlockSpec (spec) where

import qualified Data.Aeson as JSON
import Smos.Report.TimeBlock
import Smos.Report.TimeBlock.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  genValidSpec @(Block Int Int)
  jsonSpec @(Block Int Int)
  genValidSpec @TimeBlock
  jsonSpec @TimeBlock
  describe "TimeBlock" $ do
    it "encodes to the strings that it has always been encoded to" $
      map JSON.encode [TimeBlockOne, TimeBlockYear, TimeBlockMonth, TimeBlockWeek, TimeBlockDay]
        `shouldBe` ["\"OneBlock\"", "\"YearBlock\"", "\"MonthBlock\"", "\"WeekBlock\"", "\"DayBlock\""]
    it "decodes the strings that it has always been encoded to" $
      map JSON.eitherDecode ["\"OneBlock\"", "\"YearBlock\"", "\"MonthBlock\"", "\"WeekBlock\"", "\"DayBlock\""]
        `shouldBe` map Right [TimeBlockOne, TimeBlockYear, TimeBlockMonth, TimeBlockWeek, TimeBlockDay]
