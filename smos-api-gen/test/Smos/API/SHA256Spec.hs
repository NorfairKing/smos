{-# LANGUAGE TypeApplications #-}

module Smos.API.SHA256Spec (spec) where

import Smos.API
import Smos.API.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Persist

spec :: Spec
spec = do
  genValidSpec @SHA256
  persistSpec @SHA256
