{-# LANGUAGE TypeApplications #-}

module Smos.Report.OptParseSpec (spec) where

import Smos.Report.OptParse
import Smos.Report.OptParse.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ContextName
