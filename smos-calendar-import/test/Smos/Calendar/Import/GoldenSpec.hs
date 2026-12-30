{-# LANGUAGE RecordWildCards #-}

module Smos.Calendar.Import.GoldenSpec
  ( spec,
  )
where

import Autodocodec
import Autodocodec.Yaml
import qualified Conformance
import Conformance.TestUtils
import Control.DeepSeq
import Control.Exception
import qualified Data.ByteString as SB
import Data.Set (Set)
import qualified Data.Yaml.Builder as Yaml
import qualified ICal
import qualified ICal.Recurrence as ICal
import Path
import Path.IO
import Smos.Calendar.Import
import Smos.Calendar.Import.Event
import Smos.Calendar.Import.Pick
import Smos.Calendar.Import.Recur
import Smos.Calendar.Import.RecurringEvent
import Smos.Calendar.Import.Render
import Smos.Calendar.Import.ResolveLocal
import Smos.Calendar.Import.ResolveZones
import Smos.Calendar.Import.UTCEvent
import Smos.Calendar.Import.UnresolvedEvent
import Smos.Data
import Smos.Data.TestUtils
import System.Exit
import Test.Syd

spec :: Spec
spec = do
  let goldenYamlValueFile :: (Show a, Eq a, HasCodec a) => Path Abs File -> IO a -> GoldenTest a
      goldenYamlValueFile p produceActualValue =
        GoldenTest
          { goldenTestRead = do
              mContents <- forgivingAbsence $ SB.readFile (fromAbsFile p)
              pure $ case mContents of
                Nothing -> Nothing
                Just cts ->
                  case eitherDecodeYamlViaCodec cts of
                    Left _ -> Nothing -- If decoding fails, reset the golden output.
                    Right r -> Just r,
            goldenTestProduce = produceActualValue,
            goldenTestWrite = \v -> do
              cts <- evaluate $ force $ Yaml.toByteString $ toYamlViaCodec v
              ensureDir (parent p)
              SB.writeFile (fromAbsFile p) cts,
            goldenTestCompare = \actual expected ->
              if actual == expected
                then pure Nothing
                else do
                  assertion <- stringsNotEqualButShouldHaveBeenEqual (ppShow actual) (ppShow expected)
                  pure $ Just (Context assertion (goldenContext (fromAbsFile p)))
          }
  let pureGoldenYamlValueFile :: (Show a, Eq a, HasCodec a) => Path Abs File -> a -> GoldenTest a
      pureGoldenYamlValueFile p value = goldenYamlValueFile p (pure value)
  let mkGoldenTest :: Path Abs File -> Spec
      mkGoldenTest cp = describe (fromAbsFile cp) $ do
        ProcessConf {..} <- liftIO $ do
          confP <- replaceExtension ".config" cp
          mpc <- readYamlConfigFile confP
          case mpc of
            Nothing ->
              die $
                unlines
                  [ "No process conf for golden test:",
                    fromAbsFile cp,
                    "Expected one at:",
                    fromAbsFile confP
                  ]
            Just pc -> pure pc
        let parseCalHere p = do
              cts <- SB.readFile (fromAbsFile p)
              let errOrCal = parseCalendarsLenient cts
              case errOrCal of
                Left err -> die $ unlines [concat ["Failed to parse ical file: ", fromAbsFile cp], displayException err]
                Right (cals, notes) -> do
                  mapM_ (putStrLn . displayException) (Conformance.notesFixableErrors notes)
                  mapM_ (putStrLn . displayException) (Conformance.notesWarnings notes)
                  case cals of
                    [] -> die "Expected at least one calendar, got 0"
                    [cal] -> pure cal
                    _ -> die $ concat ["Expected exactly one calendar, got ", show (length cals)]
        cal <- liftIO $ parseCalHere cp
        pp <- liftIO $ replaceExtension ".parsed" cp
        it "parses the ical calendar correctly" $ do
          pureGoldenTextFile (fromAbsFile pp) $ ICal.renderVCalendar cal
        let timezones = pickTimeZones cal
        zp <- liftIO $ replaceExtension ".zones" cp
        it "parses the ical timezones correctly" $ do
          pureGoldenYamlValueFile zp timezones
        let unRecurringEvents :: RecurringEvents
            unRecurringEvents = pickEvents False cal
        rp <- liftIO $ replaceExtension ".recurring" cp
        it "picks the correct recurring events" $
          pureGoldenYamlValueFile rp unRecurringEvents
        (unresolvedEventGroupEvents, utcEvents) <-
          liftIO $
            shouldConformLenient $
              ICal.runR processConfLimit timezones $ do
                unresolvedEventGroupEvents <- recurRecurringEvents processConfLimit (unRecurringEvents :: RecurringEvents)
                utcEvents <- resolveUnresolvedEvents unresolvedEventGroupEvents
                pure (unresolvedEventGroupEvents, utcEvents)
        up <- liftIO $ replaceExtension ".unresolved" cp
        it "recurs the correct unresolved events" $
          pureGoldenYamlValueFile up (unresolvedEventGroupEvents :: UnresolvedEvents)
        uep <- liftIO $ replaceExtension ".utcevents" cp
        it "resolves the correct utc events" $
          pureGoldenYamlValueFile uep (utcEvents :: Set UTCEvents)
        ep <- liftIO $ replaceExtension ".events" cp
        let events :: Set Events
            events = resolveUTCEventsInUTC utcEvents
        it "resolves the correct events" $
          pureGoldenYamlValueFile ep events
        let smosFile :: SmosFile
            smosFile = renderAllEvents events
        sfp <- liftIO $ replaceExtension ".smos" cp
        it "renders the correct smosFile" $
          pureGoldenSmosFile sfp smosFile
  fs <- liftIO $ do
    testResourcesDir <- resolveDir' "test_resources"
    filter ((== Just ".ics") . fileExtension) . snd <$> listDirRecur testResourcesDir
  doNotRandomiseExecutionOrder $ mapM_ mkGoldenTest fs
