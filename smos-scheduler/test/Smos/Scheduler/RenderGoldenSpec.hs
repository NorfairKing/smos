{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Scheduler.RenderGoldenSpec (spec) where

import Autodocodec
import Autodocodec.Yaml
import Control.Arrow (left)
import Control.Monad
import Control.Monad.Reader
import Data.Time
import Data.Time.Zones
import Path
import Smos.Data
import Smos.Scheduler.History
import Smos.Scheduler.Render
import Smos.Scheduler.Schedule
import Test.Syd

spec :: Spec
spec = do
  let resourcesDir = [reldir|test_resources|]
  scenarioDir resourcesDir $ \scenarioFile -> do
    let rf = resourcesDir </> scenarioFile
    when (fileExtension rf == Just ".yaml") $ do
      it (concat ["passes the golden case in ", fromRelFile rf]) $ goldenByteStringFile (concat [fromRelFile rf, ".result"]) $ do
        mgtc <- liftIO $ readYamlConfigFile rf
        GoldenTestCase {..} <- case mgtc of
          Nothing -> expectationFailure "should exist."
          Just gtc -> pure gtc

        let pretendNow = utcToLocalTime utc goldenTestCaseNow
        let ctx =
              RenderContext
                { renderContextNow = goldenTestCaseNow,
                  renderContextPretendTime = pretendNow,
                  renderContextTimeZone = utcTZ
                }
        let actualValidation = addScheduleMetadata pretendNow "test" <$> runReaderT (renderTemplate goldenTestCaseTemplate) ctx
        case actualValidation of
          RenderValidationSuccess actual -> pure $ smosFileYamlBS actual
          RenderValidationFailure res -> expectationFailure $ show res

data GoldenTestCase = GoldenTestCase
  { goldenTestCaseNow :: !UTCTime,
    goldenTestCaseTemplate :: !ScheduleTemplate
  }

instance HasCodec GoldenTestCase where
  codec =
    object "GoldenTestCase" $
      GoldenTestCase
        <$> requiredFieldWith' "time" timeCodec .= goldenTestCaseNow
        <*> requiredField' "template" .= goldenTestCaseTemplate
    where
      timeFormat = "%F %T%Q"
      timeCodec = bimapCodec (left renderTimeParseError . parseTimeEither defaultTimeLocale timeFormat) (formatTime defaultTimeLocale timeFormat) codec
