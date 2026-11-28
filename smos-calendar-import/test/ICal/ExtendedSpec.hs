{-# LANGUAGE TypeApplications #-}

module ICal.ExtendedSpec (spec) where

import qualified Data.Aeson as JSON
import Data.String (fromString)
import qualified ICal
import ICal.Extended ()
import ICal.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  jsonSpec @ICal.UID
  describe "TimeZoneIdentifierParam" $
    it "roundtrips through JSON when it is quoted exactly when it has to be" $
      forAllValid $ \s -> do
        let param = fromString s :: ICal.TimeZoneIdentifierParam
        JSON.eitherDecode (JSON.encode param) `shouldBe` Right param
