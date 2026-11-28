{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Report.Comparison
  ( Comparison (..),
    comparisonFunc,
    parseComparison,
    ComparisonParseError (..),
    renderComparisonParseError,
    renderComparison,
  )
where

import Autodocodec
import Control.Arrow (left)
import Data.Aeson
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

data Comparison
  = LTC
  | LEC
  | EQC
  | GEC
  | GTC
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Comparison)

instance Validity Comparison

instance HasCodec Comparison where
  codec = bimapCodec (left renderComparisonParseError . parseComparison) renderComparison codec

comparisonFunc :: (Ord a) => Comparison -> (a -> a -> Bool)
comparisonFunc =
  \case
    LTC -> (<)
    LEC -> (<=)
    EQC -> (==)
    GEC -> (>=)
    GTC -> (<)

newtype ComparisonParseError = ComparisonParseErrorUnknown Text
  deriving (Show, Eq, Generic)

instance Validity ComparisonParseError

renderComparisonParseError :: ComparisonParseError -> String
renderComparisonParseError = \case
  ComparisonParseErrorUnknown c -> concat ["Unknown comparison: ", T.unpack c]

parseComparison :: Text -> Either ComparisonParseError Comparison
parseComparison c =
  case c of
    "lt" -> Right LTC
    "le" -> Right LEC
    "eq" -> Right EQC
    "ge" -> Right GEC
    "gt" -> Right GTC
    _ -> Left $ ComparisonParseErrorUnknown c

renderComparison :: Comparison -> Text
renderComparison =
  \case
    LTC -> "lt"
    LEC -> "le"
    EQC -> "eq"
    GEC -> "ge"
    GTC -> "gt"
