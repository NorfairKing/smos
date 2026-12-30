{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Report.Sorter where

import Autodocodec
import Control.Arrow (left)
import Control.Monad
import Cursor.Simple.Forest
import Cursor.Simple.Tree
import Data.Aeson
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map as M
import Data.Ord
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import Lens.Micro
import Smos.Data
import Smos.Report.Time hiding (P)
import Text.Megaparsec
import Text.Megaparsec.Char

data Sorter
  = SorterByFile
  | SorterByHeader
  | SorterByState
  | SorterByTag !Tag
  | SorterByProperty !PropertyName
  | SorterByPropertyTime !PropertyName
  | SorterByTimestamp !TimestampName
  | SorterReverse !Sorter
  | SorterAndThen !Sorter !Sorter
  deriving stock (Show, Eq, Generic)
  deriving (ToJSON, FromJSON) via (Autodocodec Sorter)

instance Validity Sorter

instance HasCodec Sorter where
  codec = named "Sorter" (bimapCodec (left errorBundlePretty . parseSorter) renderSorter codec <??> sorterDocs)

foldSorters :: NonEmpty Sorter -> Sorter
foldSorters (s :| ss) = foldl' SorterAndThen s ss

sorterDocs :: [Text]
sorterDocs = ["A sorter is a string of one of the following forms:", ""] <> sorterFormsDocs

sorterFormsDocs :: [Text]
sorterFormsDocs =
  [ "file",
    "header",
    "state",
    "tag:<tag>",
    "property:<property-name>",
    "property-as-time:<property-name>",
    "timestamp:<timestamp-name>",
    "reverse:<sorter>",
    "(<sorter> then <sorter>)"
  ]

sorterExamples :: [(Text, Sorter)]
sorterExamples =
  [ ("Sort by filename:", SorterByFile),
    ("Sort by whether the entry has the 'home' tag:", SorterByTag "home"),
    ("Sort by the string-representation of the value of the 'effort' property:", SorterByProperty "effort"),
    ("Sort by the time-representation of the value of the 'timewindow' property:", SorterByPropertyTime "timewindow"),
    ("Sort by the BEGIN timestamp:", SorterByTimestamp "BEGIN"),
    ("Sort by filename, in reverse:", SorterReverse SorterByFile),
    ("Sort by filename, then by the 'effort' property:", SorterByFile `SorterAndThen` SorterByProperty "effort")
  ]

sorterSortCursorList ::
  (Ord a) =>
  Sorter ->
  [(a, ForestCursor Entry)] ->
  [(a, ForestCursor Entry)]
sorterSortCursorList s =
  sortBy $ \(rpa, fca) (rpb, fcb) -> sorterOrdering s rpa (cur fca) rpb (cur fcb)
  where
    cur fc = fc ^. forestCursorSelectedTreeL . treeCursorCurrentL

sorterOrdering :: (Ord a) => Sorter -> a -> Entry -> a -> Entry -> Ordering
sorterOrdering s_ rpa fca_ rpb fcb_ = go s_ fca_ fcb_
  where
    go s ea eb =
      case s of
        SorterByFile -> compare rpa rpb
        SorterByHeader -> comparing entryHeader ea eb
        SorterByState -> comparing entryState ea eb
        SorterByTag t -> comparing ((t `elem`) . entryTags) ea eb
        SorterByPropertyTime pn ->
          comparing (\e -> M.lookup pn (entryProperties e) >>= (time . unPropertyValue)) ea eb
        SorterByProperty pn -> comparing (M.lookup pn . entryProperties) ea eb
        SorterByTimestamp tn -> comparing (fmap timestampLocalTime . M.lookup tn . entryTimestamps) ea eb
        SorterReverse s' ->
          ( \case
              GT -> LT
              EQ -> EQ
              LT -> GT
          )
            $ go s' ea eb
        SorterAndThen s1 s2 -> go s1 ea eb <> go s2 ea eb

parseSorter :: Text -> Either (ParseErrorBundle Text Void) Sorter
parseSorter = parse sorterP ""

type P = Parsec Void Text

sorterP :: P Sorter
sorterP =
  try byFileP
    <|> try byStateP
    <|> try byHeaderP
    <|> try byTagP
    <|> try byPropertyAsTimeP
    <|> try byPropertyP
    <|> try byTimestampP
    <|> try reverseP
    <|> andThenP

byFileP :: P Sorter
byFileP = do
  void $ string' "file"
  pure SorterByFile

byHeaderP :: P Sorter
byHeaderP = do
  void $ string' "header"
  pure SorterByHeader

byStateP :: P Sorter
byStateP = do
  void $ string' "state"
  pure SorterByState

byTagP :: P Sorter
byTagP = do
  void $ string' "tag:"
  SorterByTag <$> tagP

byPropertyP :: P Sorter
byPropertyP = do
  void $ string' "property:"
  SorterByProperty <$> propertyNameP

byPropertyAsTimeP :: P Sorter
byPropertyAsTimeP = do
  void $ string' "property-as-time:"
  SorterByPropertyTime <$> propertyNameP

byTimestampP :: P Sorter
byTimestampP = do
  void $ string' "timestamp:"
  SorterByTimestamp <$> timestampNameP

reverseP :: P Sorter
reverseP = do
  void $ string' "reverse:"
  SorterReverse <$> sorterP

andThenP :: P Sorter
andThenP = do
  void $ char '('
  s1 <- sorterP
  void $ string' " then "
  s2 <- sorterP
  void $ char ')'
  pure $ SorterAndThen s1 s2

tagP :: P Tag
tagP = do
  s <- many (satisfy (\c -> validTagChar c && c /= ')'))
  either fail pure $ (left renderValidationChains . parseTag) $ T.pack s

propertyNameP :: P PropertyName
propertyNameP = do
  s <- many (satisfy (\c -> validPropertyNameChar c && c /= ')'))
  either fail pure $ (left renderValidationChains . parsePropertyName) $ T.pack s

timestampNameP :: P TimestampName
timestampNameP = do
  s <- many (satisfy (\c -> validTimestampNameChar c && c /= ')'))
  either fail pure $ (left renderValidationChains . parseTimestampName) $ T.pack s

renderSorter :: Sorter -> Text
renderSorter =
  \case
    SorterByFile -> "file"
    SorterByHeader -> "header"
    SorterByState -> "state"
    SorterByTag t -> T.pack (concat ["tag:", T.unpack (unTag t)])
    SorterByProperty pn -> T.pack (concat ["property:", T.unpack (unPropertyName pn)])
    SorterByPropertyTime pn -> T.pack (concat ["property-as-time:", T.unpack (unPropertyName pn)])
    SorterByTimestamp tn -> T.pack (concat ["timestamp:", T.unpack (unTimestampName tn)])
    SorterReverse s' -> T.pack (concat ["reverse:", T.unpack (renderSorter s')])
    SorterAndThen s1 s2 -> T.concat ["(", renderSorter s1, " then ", renderSorter s2, ")"]
