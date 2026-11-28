{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Data.FormatSpec (spec) where

import Control.Monad
import Data.Aeson
import qualified Data.ByteString as SB
import Data.Maybe
import Path
import Path.IO
import Smos.Data
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let readFileByExtension ::
        forall a.
        (FromJSON a) =>
        Path Abs File ->
        IO (Either SmosDataParseError a)
      readFileByExtension tf = do
        let p =
              case fileExtension tf of
                Just ".yaml" -> parseSmosDataYaml @a
                Just ".json" -> parseSmosDataJSON @a
                Just ".pretty-json" -> parseSmosDataJSON @a
                Just ".smos" -> parseSmosData @a
                _ -> parseSmosData @a
        bs <- SB.readFile (fromAbsFile tf)
        pure $ p bs
  let shouldSucceedInParsingByExtension ::
        forall a.
        (Validity a, Show a, FromJSON a) =>
        Path Abs File ->
        IO ()
      shouldSucceedInParsingByExtension tf = do
        errOrSmosFile <- readFileByExtension @a tf
        case errOrSmosFile of
          Left err -> expectationFailure $ renderSmosDataParseError err
          Right sf -> shouldBeValid sf
  let shouldFailToParse ::
        forall a.
        (Show a, FromJSON a) =>
        Path Abs File ->
        IO (GoldenTest String)
      shouldFailToParse tf = do
        errOrSmosFile <- readFileByExtension @a tf
        errFile <- addExtension ".error" tf
        case errOrSmosFile of
          Left err -> pure $ pureGoldenStringFile (fromAbsFile errFile) (renderSmosDataParseError err)
          Right sf -> expectationFailure $ unwords ["Should have failed, but got this smos file:", ppShow sf]
  let matchingExtensions :: [String]
      matchingExtensions =
        [ ".yaml",
          ".json",
          ".pretty-json",
          ".smos"
        ]
  let forMatchingFilesIn :: Path Rel Dir -> (Path Abs File -> Spec) -> Spec
      forMatchingFilesIn d specFunc = do
        tfs <-
          runIO $ do
            trd <- makeAbsolute d
            mtfs <- forgivingAbsence (snd <$> listDirRecur trd)
            let tfs = fromMaybe [] mtfs
            pure $ filter ((`elem` map Just matchingExtensions) . fileExtension) tfs
        forM_ tfs specFunc
  let successAndFailureTests ::
        forall a.
        (Validity a, Show a, FromJSON a) =>
        Path Rel Dir ->
        Spec
      successAndFailureTests d =
        describe (fromRelDir d) $ do
          forMatchingFilesIn ([reldir|test_resources/format|] </> d </> [reldir|success|]) $ \tf -> do
            ext <- runIO $ fileExtension tf
            it (concat [fromAbsFile tf, " succesfully parses as ", ext]) $
              shouldSucceedInParsingByExtension @a tf
          forMatchingFilesIn ([reldir|test_resources/format|] </> d </> [reldir|failure|]) $ \tf ->
            it (concat [fromAbsFile tf, " successfully fails to parse"]) $ shouldFailToParse @a tf
  let shouldSucceedInParsingAsSmosFile ::
        Path Abs File ->
        IO ()
      shouldSucceedInParsingAsSmosFile tf = do
        mErrOrSf <- readSmosFile tf
        case mErrOrSf of
          Nothing -> expectationFailure "Impossible, hopefully."
          Just (Left err) -> expectationFailure (renderSmosFileParseError err)
          Just (Right sf) -> shouldBeValid sf
  forMatchingFilesIn [reldir|test_resources/success/file|] $ \tf ->
    it (concat [fromAbsFile tf, " succesfully parses as .smos"]) $
      shouldSucceedInParsingAsSmosFile tf
  successAndFailureTests @SmosFile [reldir|file|]
  successAndFailureTests @Entry [reldir|entry|]
  successAndFailureTests @Header [reldir|header|]
  successAndFailureTests @StateHistory [reldir|state-history|]
  successAndFailureTests @TodoState [reldir|state|]
  successAndFailureTests @PropertyName [reldir|property-name|]
  successAndFailureTests @PropertyValue [reldir|property-value|]
  successAndFailureTests @Contents [reldir|contents|]
  successAndFailureTests @Tag [reldir|tag|]
  successAndFailureTests @Logbook [reldir|logbook|]
  successAndFailureTests @LogbookEntry [reldir|logbook-entry|]
  successAndFailureTests @TimestampName [reldir|timestamp-name|]
  successAndFailureTests @Timestamp [reldir|timestamp|]
  describe "golden" $ do
    forMatchingFilesIn [reldir|test_resources/golden|] $ \tf -> do
      ext <- runIO $ fileExtension tf
      it (concat [fromAbsFile tf, " still succesfully parses as ", ext]) $
        shouldSucceedInParsingByExtension @SmosFile tf
