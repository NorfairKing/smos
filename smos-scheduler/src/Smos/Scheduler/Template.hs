{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Scheduler.Template
  ( Template (..),
    TemplatePiece (..),
    normaliseTemplate,
    renderTimeTemplate,
    parseTimeTemplate,
    TimeTemplateParseError (..),
    renderTimeTemplateParseError,
    renderTimeTemplatePiece,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

newtype Template = Template {unTemplate :: [TemplatePiece]}
  deriving (Show, Eq, Generic)

instance Validity Template where
  validate t = mconcat [genericValidate t, declare "The pieces are normalised" $ normaliseTemplate t == t]

normaliseTemplate :: Template -> Template
normaliseTemplate = Template . go . unTemplate
  where
    go = \case
      [] -> []
      [x] -> [x]
      (TemplatePieceLit t1 : TemplatePieceLit t2 : rest) -> go (TemplatePieceLit (T.pack (concat [T.unpack t1, T.unpack t2])) : rest)
      (p : rest) -> p : go rest

data TemplatePiece
  = -- | "Literal text", translates to "Literal text"
    TemplatePieceLit !Text
  | -- | A time formatting string
    --
    -- All leading and trailing whitespace is skipped
    --
    -- Example: "[ %F ]", translates to "2020-06-27" on "2020-06-27"
    TemplatePieceTime !Text
  | -- |  A relative time formatting string
    --
    -- All leading and trailing whitespace is skipped
    --
    -- "[ %F | tomorrow ]", translates to "2020-06-28" on "2020-06-27"
    TemplatePieceRelTime !Text !Text
  deriving (Show, Eq, Generic)

instance Validity TemplatePiece where
  validate tp =
    mconcat
      [ genericValidate tp,
        case tp of
          TemplatePieceLit t -> declare "The piece is nonempty" $ not $ T.null t
          TemplatePieceTime t -> declare "The piece is stripped" $ T.strip t == t
          TemplatePieceRelTime t1 t2 ->
            mconcat
              [ declare "The first piece is stripped" $ T.strip t1 == t1,
                declare "The second piece is stripped" $ T.strip t2 == t2
              ]
      ]

renderTimeTemplate :: Template -> Text
renderTimeTemplate = T.concat . map renderTimeTemplatePiece . unTemplate

renderTimeTemplatePiece :: TemplatePiece -> Text
renderTimeTemplatePiece = \case
  TemplatePieceLit t -> t
  TemplatePieceTime t -> T.pack (concat ["[ ", T.unpack t, " ]"])
  TemplatePieceRelTime t1 t2 -> T.pack (concat ["[ ", T.unpack t1, " | ", T.unpack t2, " ]"])

data TimeTemplateParseError = TimeTemplateParseErrorUnmatchedBracket
  deriving (Show, Eq, Generic)

instance Validity TimeTemplateParseError

renderTimeTemplateParseError :: TimeTemplateParseError -> String
renderTimeTemplateParseError = \case
  TimeTemplateParseErrorUnmatchedBracket -> "Unmatched ["

parseTimeTemplate :: Text -> Either TimeTemplateParseError Template
parseTimeTemplate = fmap Template . go . T.unpack
  where
    go :: String -> Either TimeTemplateParseError [TemplatePiece]
    go cs = case break (== '[') cs of
      (l, cs') -> do
        let h = [TemplatePieceLit (T.pack l) | not (null l)]
        t <-
          if null cs'
            then pure [] -- the string does not contain '['
            else goVar (drop 1 cs') -- The first character is '['
        pure $ h ++ t
    goVar :: String -> Either TimeTemplateParseError [TemplatePiece]
    goVar cs = case break (== ']') cs of
      (l, cs') -> do
        let h = goRelVar l
        t <-
          if null cs'
            then Left TimeTemplateParseErrorUnmatchedBracket -- the string does not contain ']'
            else go (drop 1 cs') -- The first character is ']'
        pure $ h : t
    goRelVar :: String -> TemplatePiece
    goRelVar s =
      let tt = T.strip . T.pack
       in case break (== '|') s of
            ([], []) -> TemplatePieceTime ""
            (_, []) -> TemplatePieceTime (tt s)
            (b, e) -> TemplatePieceRelTime (tt b) (tt (drop 1 e))
