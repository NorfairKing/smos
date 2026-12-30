{-# LANGUAGE TypeApplications #-}

module Smos.Server.DB.CASHashSpec (spec) where

import Smos.Server.DB.CASHash
import Smos.Server.DB.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Persist

spec :: Spec
spec = do
  genValidSpec @CASHash
  persistSpec @CASHash
