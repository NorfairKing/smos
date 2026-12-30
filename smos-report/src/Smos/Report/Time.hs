{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Report.Time where

import Autodocodec
import Control.Arrow
import Control.DeepSeq
import Data.Aeson
import Data.Function
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime)
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import Numeric.Natural
import OptEnvConf
import Smos.Data (integerToNominalDiffTime)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer (decimal)

data Time
  = TimeSeconds !Word
  | TimeMinutes !Word
  | TimeHours !Word
  | TimeDays !Word
  | TimeWeeks !Word
  | TimeMonths !Word
  | TimeYears !Word
  deriving stock (Show, Generic)
  deriving (ToJSON, FromJSON) via (Autodocodec Time)

instance Validity Time

instance NFData Time

-- [allow:HsNoCustomEq] A duration equals the same duration written in other units, which Ord relies on to be lawful.
instance Eq Time where
  (==) = (==) `on` timeSeconds

-- [allow:HsNoCustomOrd] Filters and sorters order times by duration, whatever unit they were written in.
instance Ord Time where
  compare = compare `on` timeSeconds

instance HasCodec Time where
  codec =
    named "Time" $
      dimapCodec f g $
        eitherCodec
          ( bimapCodec (left errorBundlePretty . parseTime) renderTime codec
              Autodocodec.<??> [ "Time string, for example:",
                                 " 2s",
                                 " 2 seconds",
                                 " 3m",
                                 " 3 minutes",
                                 " 4h",
                                 " 4 hours",
                                 " 5d",
                                 " 5 days",
                                 " 6w",
                                 " 6 weeks",
                                 " 7mo",
                                 " 7 months",
                                 " 8y",
                                 " 8 years"
                               ]
          )
          (codec Autodocodec.<?> "Interpreted as a number of days")
    where
      f = \case
        Left t -> t
        Right w -> TimeDays w
      g = Left

instance HasParser Time where
  settingsParser =
    setting
      [ help "A filter to filter by time",
        argument,
        reader $ eitherReader ((left errorBundlePretty . parseTime) . T.pack),
        env "TIME",
        conf "time",
        metavar "TIME_FILTER"
      ]

type P = Parsec Void Text

timeSeconds :: Time -> Natural
timeSeconds =
  \case
    TimeSeconds i -> fromIntegral i
    TimeMinutes i -> timeSeconds $ TimeSeconds (60 * i)
    TimeHours i -> timeSeconds $ TimeMinutes (60 * i)
    TimeDays i -> timeSeconds $ TimeHours (24 * i)
    TimeWeeks i -> timeSeconds $ TimeDays (7 * i)
    TimeMonths i -> timeSeconds $ TimeDays (30 * i)
    TimeYears i -> timeSeconds $ TimeDays (356 * i)

timeNominalDiffTime :: Time -> NominalDiffTime
timeNominalDiffTime = integerToNominalDiffTime . toInteger . timeSeconds

-- | Rounds to the nearest double, for showing durations.
nominalDiffTimeToDouble :: NominalDiffTime -> Double
nominalDiffTimeToDouble = realToFrac

time :: Text -> Maybe Time
time = parseMaybe timeP

parseTime :: Text -> Either (ParseErrorBundle Text Void) Time
parseTime = parse timeP "time string"

timeP :: P Time
timeP = do
  i <- decimal
  space
  c <- Text.Megaparsec.many asciiChar
  case c of
    "s" -> pure $ TimeSeconds i
    "sec" -> pure $ TimeSeconds i
    "secs" -> pure $ TimeSeconds i
    "second" -> pure $ TimeSeconds i
    "seconds" -> pure $ TimeSeconds i
    "m" -> pure $ TimeMinutes i
    "min" -> pure $ TimeMinutes i
    "mins" -> pure $ TimeMinutes i
    "minute" -> pure $ TimeMinutes i
    "minutes" -> pure $ TimeMinutes i
    "h" -> pure $ TimeHours i
    "hr" -> pure $ TimeHours i
    "hrs" -> pure $ TimeHours i
    "hour" -> pure $ TimeHours i
    "hours" -> pure $ TimeHours i
    "d" -> pure $ TimeDays i
    "day" -> pure $ TimeDays i
    "days" -> pure $ TimeDays i
    "w" -> pure $ TimeWeeks i
    "wk" -> pure $ TimeWeeks i
    "wks" -> pure $ TimeWeeks i
    "week" -> pure $ TimeWeeks i
    "weeks" -> pure $ TimeWeeks i
    "mo" -> pure $ TimeMonths i
    "mos" -> pure $ TimeMonths i
    "month" -> pure $ TimeMonths i
    "months" -> pure $ TimeMonths i
    "y" -> pure $ TimeYears i
    "ys" -> pure $ TimeYears i
    "year" -> pure $ TimeYears i
    "years" -> pure $ TimeYears i
    _ -> fail $ concat ["Unknown unit of time: ", show @String c]

renderTime :: Time -> Text
renderTime = T.pack . renderTimeString

renderTimeString :: Time -> String
renderTimeString t =
  let go singular plural i = if i == 1 then unwords ["1", singular] else unwords [show @Word i, plural]
   in case t of
        TimeSeconds i -> go "second" "seconds" i
        TimeMinutes i -> go "minute" "minutes" i
        TimeHours i -> go "hour" "hours" i
        TimeDays i -> go "day" "days" i
        TimeWeeks i -> go "week" "weeks" i
        TimeMonths i -> go "month" "months" i
        TimeYears i -> go "year" "years" i

renderTimeShort :: Time -> Text
renderTimeShort = T.pack . renderTimeStringShort

renderTimeStringShort :: Time -> String
renderTimeStringShort t =
  let go c i = show @Word i <> c
   in case t of
        TimeSeconds i -> go "s" i
        TimeMinutes i -> go "m" i
        TimeHours i -> go "h" i
        TimeDays i -> go "d" i
        TimeWeeks i -> go "w" i
        TimeMonths i -> go "mo" i
        TimeYears i -> go "y" i
