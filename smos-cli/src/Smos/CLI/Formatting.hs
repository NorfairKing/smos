{-# LANGUAGE OverloadedStrings #-}

module Smos.CLI.Formatting where

import qualified Data.Text as T
import Data.Time
import Path
import Smos.CLI.Colour
import Smos.Data
import Text.Colour
import Text.Colour.Layout

formatAsBicolourTable :: ColourSettings -> [[Chunk]] -> [Chunk]
formatAsBicolourTable cc =
  renderTable
    . ( \t ->
          t
            { tableBackground = case colourSettingsBackground cc of
                TableBackgroundConfigurationUse tb -> Just tb
                TableBackgroundConfigurationNo -> Nothing
            }
      )
    . table
    . map (map pure)

daysSince :: UTCTime -> UTCTime -> Int
daysSince now t = i
  where
    i = diffInDays now t :: Int
    diffInDays :: UTCTime -> UTCTime -> Int
    diffInDays t1 t2 = floor $ diffUTCTime t1 t2 / nominalDay

showDaysSince :: Word -> UTCTime -> UTCTime -> Chunk
showDaysSince threshold now t = fore color $ chunk $ T.pack $ concat [show i, " days"]
  where
    th1 = fromIntegral threshold :: Int
    th2 = floor ((fromIntegral threshold :: Double) / 3 * 2) :: Int
    th3 = floor ((fromIntegral threshold :: Double) / 3) :: Int
    color
      | i >= th1 = red
      | i >= th2 = yellow
      | i >= th3 = blue
      | otherwise = green
    i = daysSince now t

pathChunk :: Path b t -> Chunk
pathChunk = chunk . T.pack . toFilePath

mTodoStateChunk :: Maybe TodoState -> Chunk
mTodoStateChunk = maybe (chunk "(none)") todoStateChunk

todoStateChunk :: TodoState -> Chunk
todoStateChunk ts = mFore mcolor . chunk . unTodoState $ ts
  where
    mcolor =
      case unTodoState ts of
        "TODO" -> Just red
        "NEXT" -> Just orange
        "STARTED" -> Just orange
        "WAITING" -> Just blue
        "READY" -> Just brown
        "DONE" -> Just green
        "CANCELLED" -> Just green
        "FAILED" -> Just brightRed
        _ -> Nothing

mFore :: Maybe Colour -> Chunk -> Chunk
mFore = maybe id fore

timestampChunk :: TimestampName -> Timestamp -> Chunk
timestampChunk tsn = mFore (timestampNameColor tsn) . chunk . timestampText

timestampNameChunk :: TimestampName -> Chunk
timestampNameChunk tsn = mFore (timestampNameColor tsn) . chunk . unTimestampName $ tsn

timestampNameColor :: TimestampName -> Maybe Colour
timestampNameColor tsn =
  case unTimestampName tsn of
    "AFTER" -> Just blue
    "BEGIN" -> Just brown
    "DEADLINE" -> Just red
    "END" -> Just brown
    "SCHEDULED" -> Just orange
    _ -> Nothing

headerChunk :: Header -> Chunk
headerChunk = fore yellow . chunk . unHeader

propertyValueChunk :: PropertyName -> PropertyValue -> Chunk
propertyValueChunk pn = mFore (propertyNameColor pn) . chunk . unPropertyValue

propertyNameColor :: PropertyName -> Maybe Colour
propertyNameColor pn =
  case unPropertyName pn of
    "assignee" -> Just blue
    "brainpower" -> Just brown
    "client" -> Just green
    "estimate" -> Just green
    "goal" -> Just orange
    "timewindow" -> Just magenta
    "url" -> Just green
    _ -> Nothing

tagChunk :: Tag -> Chunk
tagChunk = fore cyan . chunk . unTag

intChunk :: Int -> Chunk
intChunk = chunk . T.pack . show

orange :: Colour
orange = color256 214

brown :: Colour
brown = color256 166
