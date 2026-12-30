{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Query.Commands.Clock
  ( smosQueryClock,
  )
where

import Conduit
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import qualified Data.Conduit.List as C
import qualified Data.Text as T
import Data.Tree
import Data.Validity.Path ()
import qualified Data.Yaml.Builder as Yaml
import Smos.Query.Clock.Types
import Smos.Query.Commands.Import
import Smos.Report.Clock
import Smos.Report.Period
import Smos.Report.Time (nominalDiffTimeToDouble)
import Smos.Report.TimeBlock
import Text.Printf

smosQueryClock :: ClockSettings -> Q ()
smosQueryClock ClockSettings {..} = do
  zone <- liftIO loadLocalTZ
  now <- liftIO getCurrentTime
  let today = localDay (utcToLocalTimeTZ zone now)
  tups <-
    sourceToList $
      streamSmosFiles clockSettingsHideArchive
        .| streamParseSmosFiles
        .| ( case clockSettingsFilter of
               Nothing -> C.map id
               Just f -> C.map (\(rp, sf) -> (,) rp (zeroOutByFilter f rp sf))
           )
        .| C.mapMaybe (uncurry (findFileTimes now))
        .| C.mapMaybe (trimFileTimes zone (periodInterval today clockSettingsPeriod))
  let clockTable = makeClockTable $ divideIntoClockTimeBlocks zone clockSettingsBlock tups
  out <- asks envOutputHandle
  case clockSettingsOutputFormat of
    OutputFormatPretty -> do
      colourSettings <- asks envColourSettings
      outputChunks $
        renderClockTable colourSettings clockSettingsReportStyle clockSettingsFormat $
          clockTableRows clockTable
    OutputFormatYaml -> liftIO $ SB.hPutStr out $ Yaml.toByteString clockTable
    OutputFormatJSON -> liftIO $ LB.hPutStr out $ JSON.encode clockTable
    OutputFormatJSONPretty -> liftIO $ LB.hPutStr out $ JSON.encodePretty clockTable

clockTableRows :: ClockTable -> [ClockTableRow]
clockTableRows ctbs =
  case ctbs of
    [] -> []
    [ctb] -> goFs (blockEntries ctb) ++ allTotalRow
    _ -> goBs ctbs ++ allTotalRow
  where
    allTotalRow = [ClockTableRowAllTotal $ sumTable ctbs]
    goBs :: [ClockTableBlock] -> [ClockTableRow]
    goBs = concatMap goB
    goB :: ClockTableBlock -> [ClockTableRow]
    goB b@Block {..} = ClockTableRowBlockTitle blockTitle : goFs blockEntries ++ [ClockTableRowBlockTotal $ sumBlock b]
    goFs :: [ClockTableFile] -> [ClockTableRow]
    goFs = concatMap goF
    goF :: ClockTableFile -> [ClockTableRow]
    goF ClockTableFile {..} =
      ClockTableRowFile clockTableFile (sumForest clockTableFileForest) : goHF 0 clockTableFileForest
      where
        goHF :: Int -> Forest ClockTableHeaderEntry -> [ClockTableRow]
        goHF l = concatMap $ goHT l
        goHT :: Int -> Tree ClockTableHeaderEntry -> [ClockTableRow]
        goHT l t@(Node ClockTableHeaderEntry {..} f) =
          ClockTableRowEntry l clockTableHeaderEntryHeader clockTableHeaderEntryTime (sumTree t)
            : goHF (l + 1) f
    sumTable :: ClockTable -> NominalDiffTime
    sumTable = sumDiffTimes . map sumBlock
    sumBlock :: ClockTableBlock -> NominalDiffTime
    sumBlock = sumDiffTimes . map sumFile . blockEntries
    sumFile :: ClockTableFile -> NominalDiffTime
    sumFile = sumForest . clockTableFileForest
    sumTree :: Tree ClockTableHeaderEntry -> NominalDiffTime
    sumTree = sumDiffTimes . map clockTableHeaderEntryTime . flatten
    sumForest :: Forest ClockTableHeaderEntry -> NominalDiffTime
    sumForest = sumDiffTimes . map sumTree

-- We want the following columns
--
-- block title
-- file name    headers and   time
--                           total time
renderClockTable :: ColourSettings -> ClockReportStyle -> ClockFormat -> [ClockTableRow] -> [Chunk]
renderClockTable colourSettings crs fmt = formatAsBicolourTable colourSettings . concatMap renderRows
  where
    renderRows :: ClockTableRow -> [[Chunk]]
    renderRows =
      \case
        ClockTableRowBlockTitle t -> [[blockTitleChunk t]]
        ClockTableRowFile rp ndt ->
          [ [ fore green $ pathChunk rp,
              chunk "",
              chunk "",
              chunk "",
              fore green $ chunk $ renderNominalDiffTime fmt ndt
            ]
          ]
        ClockTableRowEntry i h ndt ndtt ->
          case crs of
            ClockReportStyleFlat ->
              [ if ndt == 0
                  then []
                  else
                    [ chunk "",
                      chunk " ",
                      headerChunk h,
                      chunk $ renderNominalDiffTime fmt ndt
                    ]
              ]
            ClockReportStyleForest ->
              [ [ chunk "",
                  chunk " ",
                  headerChunk $ Header $ T.pack $ concat [replicate (2 * i) ' ', T.unpack (unHeader h)],
                  chunk $
                    if ndt == 0
                      then ""
                      else renderNominalDiffTime fmt ndt,
                  fore brown $
                    chunk $
                      if ndt == ndtt
                        then ""
                        else renderNominalDiffTime fmt ndtt
                ]
              ]
        ClockTableRowBlockTotal t ->
          [ map
              (fore blue)
              [chunk "", chunk "", chunk "Total:", chunk $ renderNominalDiffTime fmt t],
            replicate 5 emptyCell
          ]
        ClockTableRowAllTotal t ->
          [ map
              (fore blue)
              [chunk "", chunk "", chunk "Total:", chunk $ renderNominalDiffTime fmt t]
          ]
    blockTitleChunk :: Text -> Chunk
    blockTitleChunk = fore blue . chunk
    emptyCell :: Chunk
    emptyCell = chunk ""

renderNominalDiffTime :: ClockFormat -> NominalDiffTime -> Text
renderNominalDiffTime fmt ndt =
  case fmt of
    ClockFormatTemporal res ->
      T.intercalate ":" $
        concat
          [ [T.pack $ printf "%5.2d" hours | res <= TemporalClockResolutionHours],
            [T.pack $ printf "%.2d" minutes | res <= TemporalClockResolutionMinutes],
            [T.pack $ printf "%.2d" seconds | res <= TemporalClockResolutionSeconds]
          ]
    ClockFormatDecimal res ->
      case res of
        DecimalClockResolutionHours -> T.pack $ printf "%5.0f" fractionalHours
        DecimalClockResolutionQuarter -> T.pack $ printf "%5.2f" quarters
        DecimalClockResolutionResolution w -> T.pack $ printf (concat ["%5.", show @Word w, "f"]) fractionalHours
  where
    fractionalHours = nominalDiffTimeToDouble ndt / (60 * 60)
    quarters = integerToDouble (round (fractionalHours * 4)) / 4
    totalSeconds = round ndt :: Int
    totalMinutes = totalSeconds `div` secondsInAMinute
    totalHours = totalMinutes `div` minutesInAnHour
    secondsInAMinute = 60
    minutesInAnHour = 60
    hours = totalHours
    minutes = totalMinutes - minutesInAnHour * totalHours
    seconds = totalSeconds - secondsInAMinute * totalMinutes

sumDiffTimes :: [NominalDiffTime] -> NominalDiffTime
sumDiffTimes = foldl' (+) 0

-- | Rounds to the nearest double, for showing durations.
integerToDouble :: Integer -> Double
integerToDouble = fromInteger
