{-# LANGUAGE LambdaCase #-}

module Smos.Data.TestUtils where

import Control.Monad
import qualified Data.Text.Encoding as TE
import Path
import Smos.Data
import Test.Syd

pureGoldenSmosFile :: Path Abs File -> SmosFile -> GoldenTest SmosFile
pureGoldenSmosFile path = goldenSmosFile path . pure

goldenSmosFile :: Path Abs File -> IO SmosFile -> GoldenTest SmosFile
goldenSmosFile absFile produceSmosFile =
  GoldenTest
    { goldenTestRead = do
        mErrOrRes <- readSmosFile absFile
        forM mErrOrRes $ \case
          Left err -> expectationFailure (renderSmosFileParseError err)
          Right smosFile -> pure smosFile,
      goldenTestProduce = produceSmosFile,
      goldenTestWrite = writeSmosFile absFile,
      goldenTestCompare = \actual expected ->
        if actual == expected
          then pure Nothing
          else do
            let actualBS = smosFileBS actual
            let expectedBS = smosFileBS expected
            assertion <- case (,) <$> TE.decodeUtf8' actualBS <*> TE.decodeUtf8' expectedBS of
              Left _ -> bytestringsNotEqualButShouldHaveBeenEqual actualBS expectedBS
              Right (actualText, expectedText) -> textsNotEqualButShouldHaveBeenEqual actualText expectedText
            pure $
              Just $
                Context
                  assertion
                  (goldenContext (fromAbsFile absFile))
    }
