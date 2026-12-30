{-# LANGUAGE TypeApplications #-}

module Smos.DrawSpec (spec) where

import Smos.Draw
import Smos.Draw.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @EntryStats
  monoidSpec @EntryStats
