{-# LANGUAGE TypeApplications #-}

module Smos.API.PasswordSpec (spec) where

import Smos.API
import Smos.API.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Password
