{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Report.Projection where

import Autodocodec
import Control.Arrow (left)
import Control.Monad
import Cursor.Simple.Forest
import Cursor.Simple.Tree
import Data.Aeson as JSON
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Path ()
import Data.Void
import Data.Yaml.Builder as Yaml
import GHC.Generics (Generic)
import Lens.Micro
import Path
import Smos.Data
import Text.Megaparsec
import Text.Megaparsec.Char

data Projection
  = ProjectionOntoFile
  | ProjectionOntoHeader
  | ProjectionOntoState
  | ProjectionOntoTag !Tag
  | ProjectionOntoProperty !PropertyName
  | ProjectionOntoTimestamp !TimestampName
  | ProjectionOntoAncestor !Projection
  deriving stock (Show, Eq, Generic)
  deriving (ToJSON, FromJSON) via (Autodocodec Projection)

instance Validity Projection

instance HasCodec Projection where
  codec = named "Projection" (bimapCodec (left errorBundlePretty . parseProjection) renderProjection codec <??> projectionDocs)

projectionDocs :: [Text]
projectionDocs =
  [ "A column (projection) is a string of one of the following forms:",
    ""
  ]
    <> projectionFormsDocs

projectionFormsDocs :: [Text]
projectionFormsDocs =
  [ "file",
    "state",
    "header",
    "tag:<tag-name>",
    "property:<property-name>",
    "timestamp:<timestamp-name>",
    "ancestor:<projection>"
  ]

projectionExamples :: [(Text, Projection)]
projectionExamples =
  [ ("A column with whether the entry has the 'toast' tag:", ProjectionOntoTag "toast"),
    ("A column with the value of the 'effort' property:", ProjectionOntoProperty "effort"),
    ("A column with the value of the 'DEADLINE' timestamp:", ProjectionOntoTimestamp "DEADLINE"),
    ("A column with whether the entry has an ancestor with the 'toast' tag:", ProjectionOntoAncestor (ProjectionOntoTag "toast"))
  ]

data Projectee
  = ProjecteeFileProjection !(Path Rel File)
  | ProjecteeHeaderProjection !Header
  | ProjecteeStateProjection !(Maybe TodoState)
  | ProjecteeTagProjection !(Maybe Tag)
  | ProjecteePropertyProjection !PropertyName !(Maybe PropertyValue)
  | ProjecteeTimestampProjection !TimestampName !(Maybe Timestamp)
  deriving (Show, Generic)

instance Validity Projectee

-- [allow:HsJsonViaAutodocodec] A projectee is only ever written, and its value does not say which projection made it, so there is no decoder for a codec to share.
instance ToJSON Projectee where
  toJSON = \case
    ProjecteeFileProjection p -> toJSON p
    ProjecteeHeaderProjection h -> toJSON h
    ProjecteeStateProjection mts -> toJSON mts
    ProjecteeTagProjection mt -> toJSON mt
    ProjecteePropertyProjection _ mpv -> toJSON mpv
    ProjecteeTimestampProjection _ mt -> toJSON mt

-- [allow:HsJsonViaAutodocodec] A projectee is only ever written, and its value does not say which projection made it, so there is no decoder for a codec to share.
instance ToYaml Projectee where
  toYaml = \case
    ProjecteeFileProjection p -> toYaml p
    ProjecteeHeaderProjection h -> toYaml h
    ProjecteeStateProjection mts -> toYaml mts
    ProjecteeTagProjection mt -> toYaml mt
    ProjecteePropertyProjection _ mpv -> toYaml mpv
    ProjecteeTimestampProjection _ mt -> toYaml mt

instance Semigroup Projectee where
  p1 <> p2 =
    case (p1, p2) of
      (ProjecteeTagProjection mt1, ProjecteeTagProjection mt2) -> ProjecteeTagProjection $ mt1 <|> mt2
      (ProjecteePropertyProjection pn1 mpv1, ProjecteePropertyProjection pn2 mpv2) ->
        if pn1 == pn2
          then ProjecteePropertyProjection pn1 $ mpv1 <|> mpv2
          else p1
      (_, _) -> p1

performProjectionNE :: NonEmpty Projection -> Path Rel File -> ForestCursor Entry -> NonEmpty Projectee
performProjectionNE ne rp fc = NE.map (\p -> performProjection p rp fc) ne

performProjection :: Projection -> Path Rel File -> ForestCursor Entry -> Projectee
performProjection p rp fc =
  let cur = fc ^. forestCursorSelectedTreeL . treeCursorCurrentL
   in case p of
        ProjectionOntoFile -> ProjecteeFileProjection rp
        ProjectionOntoHeader -> ProjecteeHeaderProjection $ entryHeader cur
        ProjectionOntoState -> ProjecteeStateProjection $ entryState cur
        ProjectionOntoTag t ->
          ProjecteeTagProjection $
            if t `elem` entryTags cur
              then Just t
              else Nothing
        ProjectionOntoProperty pn -> ProjecteePropertyProjection pn $ M.lookup pn $ entryProperties cur
        ProjectionOntoTimestamp tn -> ProjecteeTimestampProjection tn $ M.lookup tn $ entryTimestamps cur
        ProjectionOntoAncestor p' ->
          ( case forestCursorSelectAbove fc of
              Nothing -> id
              Just fc' -> (<> performProjection p rp fc')
          )
            $ performProjection p' rp fc

type P = Parsec Void Text

parseProjection :: Text -> Either (ParseErrorBundle Text Void) Projection
parseProjection = parse projectionP ""

projectionP :: P Projection
projectionP =
  try ontoFileP
    <|> try ontoHeaderP
    <|> try ontoStateP
    <|> try ontoTagP
    <|> try ontoPropertyP
    <|> try ontoTimestampP
    <|> ontoAncestorP

ontoFileP :: P Projection
ontoFileP = do
  void $ string' "file"
  pure ProjectionOntoFile

ontoHeaderP :: P Projection
ontoHeaderP = do
  void $ string' "header"
  pure ProjectionOntoHeader

ontoTagP :: P Projection
ontoTagP = do
  void $ string' "tag:"
  ProjectionOntoTag <$> tagP

ontoStateP :: P Projection
ontoStateP = do
  void $ string' "state"
  pure ProjectionOntoState

ontoPropertyP :: P Projection
ontoPropertyP = do
  void $ string' "property:"
  ProjectionOntoProperty <$> propertyNameP

ontoTimestampP :: P Projection
ontoTimestampP = do
  void $ string' "timestamp:"
  ProjectionOntoTimestamp <$> timestampNameP

ontoAncestorP :: P Projection
ontoAncestorP = do
  void $ string' "ancestor:"
  ProjectionOntoAncestor <$> projectionP

tagP :: P Tag
tagP = do
  s <- many (satisfy validTagChar)
  either fail pure $ (left renderValidationChains . parseTag) $ T.pack s

propertyNameP :: P PropertyName
propertyNameP = do
  s <- many (satisfy validPropertyNameChar)
  either fail pure $ (left renderValidationChains . parsePropertyName) $ T.pack s

timestampNameP :: P TimestampName
timestampNameP = do
  s <- many (satisfy validTimestampNameChar)
  either fail pure $ (left renderValidationChains . parseTimestampName) $ T.pack s

renderProjection :: Projection -> Text
renderProjection =
  \case
    ProjectionOntoFile -> "file"
    ProjectionOntoHeader -> "header"
    ProjectionOntoState -> "state"
    ProjectionOntoTag t -> T.pack (concat ["tag:", T.unpack (unTag t)])
    ProjectionOntoProperty pn -> T.pack (concat ["property:", T.unpack (unPropertyName pn)])
    ProjectionOntoAncestor p -> T.pack (concat ["ancestor:", T.unpack (renderProjection p)])
    ProjectionOntoTimestamp p -> T.pack (concat ["timestamp:", T.unpack (unTimestampName p)])
