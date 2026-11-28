{-# LANGUAGE TypeApplications #-}

module Smos.Report.NextSpec (spec) where

import Smos.Directory.Archive.Gen ()
import Smos.Directory.ShouldPrint
import Smos.Directory.TestUtils
import Smos.Report.Filter.Gen ()
import Smos.Report.Next
import Smos.Report.Next.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  genValidSpec @NextActionReport
  jsonSpec @NextActionReport
  genValidSpec @NextActionEntry
  jsonSpec @NextActionEntry
  modifyMaxSuccess (`div` 10) $
    describe "produceNextActionReport" $
      it "produces valid reports for interesting stores" $
        forAllValid $
          \mFilter ->
            forAllValid $ \ha ->
              withInterestingStore $ \dc -> do
                nar <- produceNextActionReport mFilter ha ShouldPrintDont dc
                shouldBeValid nar
