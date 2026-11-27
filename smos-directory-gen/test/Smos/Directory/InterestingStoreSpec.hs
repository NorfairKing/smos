{-# LANGUAGE TypeApplications #-}

module Smos.Directory.InterestingStoreSpec (spec) where

import Smos.Directory.InterestingStore
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @InterestingStore
