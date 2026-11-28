{-# LANGUAGE LambdaCase #-}

module Smos.Data.CompatibilitySpec (spec) where

import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as SB
import Data.SemVer as Version
import qualified Data.Set as S
import Path
import Path.IO
import Smos.Data
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let parseFunction :: String -> Maybe (ByteString -> Either SmosFileParseError SmosFile)
      parseFunction = \case
        ".smos" -> Just parseSmosFile
        ".yaml" -> Just parseSmosFileYaml
        ".json" -> Just parseSmosFileJSON
        ".pretty-json" -> Just parseSmosFileJSON
        _ -> Nothing
  let versionParsesSuccesfullySpec :: Version -> Spec
      versionParsesSuccesfullySpec v =
        do
          dir <- liftIO $ parseRelDir (concat ["test_resources/compatibility/v", Version.toString v])
          scenarioDir dir $ \rf ->
            it "parses succesfully" $ do
              let p = dir </> rf
              bs <- SB.readFile (fromRelFile p)
              ext <- fileExtension p
              case parseFunction ext of
                Nothing -> expectationFailure $ concat ["unknown file format: ", ext]
                Just parseFunc -> case parseFunc bs of
                  Left err -> expectationFailure $ renderSmosFileParseError err
                  Right r -> shouldBeValid r
  let versionFailsToParseNicelySpec :: Version -> Spec
      versionFailsToParseNicelySpec v =
        do
          dir <- liftIO $ parseRelDir (concat ["test_resources/compatibility/v", Version.toString v])
          scenarioDir dir $ \rf ->
            it "fails to parse, nicely" $ do
              let p = dir </> rf
              bs <- SB.readFile (fromRelFile p)
              ext <- fileExtension p
              case parseFunction ext of
                Nothing -> expectationFailure $ concat ["unknown file format: ", ext]
                Just parseFunc -> case parseFunc bs of
                  Left _ -> pure ()
                  Right r -> shouldBeValid r
  let supportedVersions =
        S.fromList
          [ version 0 0 0 [] [],
            oldestParsableDataVersion,
            currentDataVersion,
            version 1 0 0 [] [],
            newestParsableDataVersion
          ]
  describe "oldestParsableDataVersion" $ it "is older than the current version" $ oldestParsableDataVersion <= currentDataVersion
  describe "newestParsableDataVersion" $ it "is newer than the current version" $ currentDataVersion <= newestParsableDataVersion
  forM_ supportedVersions versionParsesSuccesfullySpec
  versionFailsToParseNicelySpec (version 2 0 0 [] [])
  it "outputs the same error every time" $ do
    p <- resolveFile' "test_resources/version-too-new.smos"
    r <- readSmosFile p
    case r of
      Nothing -> expectationFailure "File should have existed."
      Just errOrSmosFile -> case errOrSmosFile of
        Left err -> pure $ pureGoldenStringFile "test_resources/version-too-new.error" (renderSmosFileParseError err)
        Right res ->
          expectationFailure $
            unlines
              [ "Should have failed to parse, but parsed this instead:",
                ppShow res
              ]
