{-# LANGUAGE TypeApplications #-}

module ICal.ExtendedSpec (spec) where

import qualified ICal
import ICal.Extended ()
import ICal.Gen ()
import Test.Syd
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  jsonSpec @ICal.UID
