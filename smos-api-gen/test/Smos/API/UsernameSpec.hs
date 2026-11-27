{-# LANGUAGE TypeApplications #-}

module Smos.API.UsernameSpec (spec) where

import Smos.API.Gen ()
import Smos.API.Username
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @UsernameChar
