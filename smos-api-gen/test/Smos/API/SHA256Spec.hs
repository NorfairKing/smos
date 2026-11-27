{-# LANGUAGE TypeApplications #-}

module Smos.API.SHA256Spec (spec) where

import Smos.API
import Smos.API.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @SHA256
