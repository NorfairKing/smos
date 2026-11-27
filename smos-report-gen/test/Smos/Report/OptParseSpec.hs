{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Report.OptParseSpec (spec) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import OptEnvConf.Test
import Smos.Report.OptParse
import Smos.Report.OptParse.Gen ()
import Smos.Report.Sorter
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ContextName
  describe "parseSorterOptions" $ do
    it "reads one sorter from the configuration" $
      parserConfTest
        parseSorterOptions
        (KeyMap.fromList [("sorter", JSON.String "file")])
        ByFile
    it "reads a list of sorters from the configuration" $
      parserConfTest
        parseSorterOptions
        (KeyMap.fromList [("sorter", JSON.toJSON ["file", "state" :: String])])
        (AndThen ByFile ByState)
  describe "parseWorkReportSettings" $ do
    it "reads one sorter from the configuration" $
      parserConfTest
        (workReportSettingSorter <$> parseWorkReportSettings)
        (KeyMap.fromList [("sorter", JSON.String "file")])
        (Just ByFile)
    it "reads a list of sorters from the configuration" $
      parserConfTest
        (workReportSettingSorter <$> parseWorkReportSettings)
        (KeyMap.fromList [("sorter", JSON.toJSON ["file", "state" :: String])])
        (Just (AndThen ByFile ByState))
