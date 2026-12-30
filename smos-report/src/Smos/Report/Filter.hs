{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Smos.Report.Filter where

import Autodocodec
import Conduit
import Control.Arrow
import Control.DeepSeq
import Control.Monad
import Cursor.Simple.Forest
import Cursor.Simple.Tree
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Char as Char
import qualified Data.Conduit.Combinators as C
import Data.Function
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Set (Set)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Path ()
import GHC.Exts (IsList (..))
import GHC.Generics (Generic)
import Lens.Micro
import Path
import Smos.Data
import Smos.Report.Comparison
import Smos.Report.Time hiding (P)
import qualified Text.Megaparsec as MP
import Text.Parsec.Combinator
import Text.Parsec.Error
import Text.Parsec.Pos
import Text.Parsec.Prim
import Text.ParserCombinators.Parsec.Char
import Text.Read (readMaybe)
import Text.Show.Pretty (ppShow)

mFilterConduit :: (Monad m) => Maybe (Filter a) -> ConduitT a a m ()
mFilterConduit = maybe (C.map id) filterConduit

filterConduit :: (Monad m) => Filter a -> ConduitT a a m ()
filterConduit = C.filter . filterPredicate

data Paren
  = ParenOpen
  | ParenClosed
  deriving (Show, Eq, Generic)

instance Validity Paren

instance NFData Paren

renderParen :: Paren -> Char
renderParen =
  \case
    ParenOpen -> '('
    ParenClosed -> ')'

data BinOp
  = BinOpAnd
  | BinOpOr
  deriving (Show, Eq, Generic)

instance Validity BinOp

instance NFData BinOp

renderBinOp :: BinOp -> Text
renderBinOp =
  \case
    BinOpAnd -> "and"
    BinOpOr -> "or"

newtype Piece = Piece
  { unPiece :: Text
  }
  deriving stock (Generic)
  deriving newtype (Show, IsString, Eq)

instance Validity Piece where
  validate p@(Piece t) =
    mconcat
      [ genericValidate p,
        declare "The piece is not empty" $ not $ T.null t,
        decorate "The characters are restricted" $ decorateList (T.unpack t) validateRestrictedChar
      ]

validateRestrictedChar :: Char -> Validation
validateRestrictedChar c =
  decorate "The character is restricted" $
    mconcat
      -- declare "The character is not a UTF16 surrogate codepoint" $ not $ isUtf16SurrogateCodePoint c
      -- Only need to check one of these.
      [declare "The character is printable" $ Char.isPrint c, validateExtraRestrictedChar c]

validateExtraRestrictedChar :: Char -> Validation
validateExtraRestrictedChar c =
  decorate "The character is restricted" $
    mconcat
      [ declare "The character is not a space" $ not $ Char.isSpace c,
        declare "The character is not an open bracket" $ c /= '(',
        declare "The character is not an close bracket" $ c /= ')',
        declare "The character is not a column" $ c /= ':'
      ]

instance NFData Piece

data Part
  = PartParen !Paren
  | PartSpace
  | PartColumn
  | PartPiece !Piece
  | PartBinOp !BinOp
  deriving (Show, Eq, Generic)

instance Validity Part

instance NFData Part

renderPart :: Part -> Text
renderPart =
  \case
    PartParen p -> T.singleton $ renderParen p
    PartSpace -> " "
    PartColumn -> ":"
    PartPiece p -> unPiece p
    PartBinOp bo -> renderBinOp bo

newtype Parts = Parts
  { unParts :: [Part]
  }
  deriving stock (Generic)
  deriving newtype (Show, Eq)

instance IsList Parts where
  type Item Parts = Part
  fromList = Parts
  toList = unParts

instance Validity Parts where
  validate p@(Parts ps) =
    mconcat
      [ genericValidate p,
        declare "There are no two unfitting consequtive pieces" $
          let go = \case
                [] -> True
                [_] -> True
                (p1 : p2 : rest) ->
                  let b =
                        case p1 of
                          PartPiece _ ->
                            case p2 of
                              PartPiece _ -> False
                              PartBinOp _ -> False
                              PartParen {} -> True
                              PartSpace {} -> True
                              PartColumn {} -> True
                          PartParen {} -> True
                          PartSpace {} -> True
                          PartColumn {} -> True
                          PartBinOp {} -> True
                   in b && go (p2 : rest)
           in go ps
      ]

renderParts :: Parts -> Text
renderParts = T.concat . map renderPart . unParts

parseParts :: Text -> Either ParseError Parts
parseParts = parse partsP "parts"

partsP :: TP Parts
partsP = Parts <$> many partP

parsePart :: Text -> Either ParseError Part
parsePart = parse partP "part"

partP :: TP Part
partP =
  choice
    [ void (char ':') >> pure PartColumn,
      void (char '(') >> pure (PartParen ParenOpen),
      void (char ')') >> pure (PartParen ParenClosed),
      void (char ' ') >> pure PartSpace,
      do
        letters <- many1 $
          satisfy $ \c ->
            validationIsValid (validateRestrictedChar c)
              && c `notElem` (":() " :: [Char])
        pure $ case letters of
          "and" -> PartBinOp BinOpAnd
          "or" -> PartBinOp BinOpOr
          p -> PartPiece $ Piece $ T.pack p
    ]

type TP = Parsec Text ()

type PP = Parsec [Part] ()

part :: (Monad m) => (Part -> Bool) -> ParsecT [Part] u m Part
part func = tokenPrim showPart nextPos testPart
  where
    showPart = show @Part
    testPart x =
      if func x
        then Just x
        else Nothing
    nextPos pos x _ = updatePosPart pos x
      where
        updatePosPart :: SourcePos -> Part -> SourcePos
        updatePosPart sp p =
          let l =
                case p of
                  PartParen _ -> 1
                  PartSpace -> 1
                  PartColumn -> 1
                  PartPiece (Piece t) -> T.length t
                  PartBinOp bo ->
                    case bo of
                      BinOpAnd -> 3
                      BinOpOr -> 2
           in incSourceColumn sp l

pieceP :: PP Piece
pieceP = do
  p <- part (const True)
  case p of
    PartPiece t -> pure t
    PartParen {} -> fail "expected piece"
    PartSpace {} -> fail "expected piece"
    PartColumn {} -> fail "expected piece"
    PartBinOp {} -> fail "expected piece"

data KeyWord
  = KeyWordFile
  | KeyWordTime
  | KeyWordHeader
  | KeyWordTodoState
  | KeyWordProperties
  | KeyWordTags
  | KeyWordCursor
  | KeyWordLevel
  | KeyWordParent
  | KeyWordAncestor
  | KeyWordChild
  | KeyWordLegacy
  | KeyWordAny
  | KeyWordAll
  | KeyWordHas
  | KeyWordVal
  | KeyWordFst
  | KeyWordSnd
  | KeyWordMaybe
  | KeyWordSub
  | KeyWordOrd
  | KeyWordNot
  deriving (Show, Eq)

parseKeyword :: Text -> Maybe KeyWord
parseKeyword =
  \case
    "file" -> Just KeyWordFile
    "time" -> Just KeyWordTime
    "header" -> Just KeyWordHeader
    "state" -> Just KeyWordTodoState
    "property" -> Just KeyWordProperties
    "properties" -> Just KeyWordProperties
    "tag" -> Just KeyWordTags
    "tags" -> Just KeyWordTags
    "cursor" -> Just KeyWordCursor
    "level" -> Just KeyWordLevel
    "parent" -> Just KeyWordParent
    "ancestor" -> Just KeyWordAncestor
    "child" -> Just KeyWordChild
    "legacy" -> Just KeyWordLegacy
    "any" -> Just KeyWordAny
    "all" -> Just KeyWordAll
    "has" -> Just KeyWordHas
    "val" -> Just KeyWordVal
    "fst" -> Just KeyWordFst
    "snd" -> Just KeyWordSnd
    "maybe" -> Just KeyWordMaybe
    "sub" -> Just KeyWordSub
    "ord" -> Just KeyWordOrd
    "not" -> Just KeyWordNot
    _ -> Nothing

parseKeywordPiece :: Piece -> Maybe KeyWord
parseKeywordPiece = parseKeyword . unPiece

renderKeyWord :: KeyWord -> Text
renderKeyWord =
  \case
    KeyWordFile -> "file"
    KeyWordTime -> "time"
    KeyWordHeader -> "header"
    KeyWordTodoState -> "state"
    KeyWordProperties -> "property"
    KeyWordTags -> "tag"
    KeyWordCursor -> "cursor"
    KeyWordLevel -> "level"
    KeyWordParent -> "parent"
    KeyWordAncestor -> "ancestor"
    KeyWordChild -> "child"
    KeyWordLegacy -> "legacy"
    KeyWordAny -> "any"
    KeyWordAll -> "all"
    KeyWordHas -> "has"
    KeyWordVal -> "val"
    KeyWordFst -> "fst"
    KeyWordSnd -> "snd"
    KeyWordMaybe -> "maybe"
    KeyWordSub -> "sub"
    KeyWordOrd -> "ord"
    KeyWordNot -> "not"

data Ast
  = AstBinOp !Ast !BinOp !Ast
  | AstUnOp !Piece !Ast
  | AstPiece !Piece
  deriving (Show, Eq, Generic)

instance Validity Ast

instance NFData Ast

renderAstParts :: Ast -> Parts
renderAstParts = Parts . go
  where
    go =
      \case
        AstPiece p -> [PartPiece p]
        AstUnOp p a -> PartPiece p : PartColumn : go a
        AstBinOp a1 bo a2 ->
          concat
            [ [PartParen ParenOpen],
              go a1,
              [PartSpace, PartBinOp bo, PartSpace],
              go a2,
              [PartParen ParenClosed]
            ]

parseAstParts :: Parts -> Either ParseError Ast
parseAstParts = parse astP "ast" . unParts

astP :: PP Ast
astP = choice [try astBinOpP, try astUnOpP, AstPiece <$> pieceP]

astBinOpP :: PP Ast
astBinOpP = do
  parenP ParenOpen
  void $ optional spaceP
  a1 <- astP
  void $ optional spaceP
  bo <- binOpP
  void $ optional spaceP
  a2 <- astP
  void $ optional spaceP
  parenP ParenClosed
  pure $ AstBinOp a1 bo a2

binOpP :: PP BinOp
binOpP = do
  PartBinOp bo <-
    part
      ( \case
          PartBinOp _ -> True
          PartParen {} -> False
          PartSpace {} -> False
          PartColumn {} -> False
          PartPiece {} -> False
      )
  pure bo

astUnOpP :: PP Ast
astUnOpP = do
  p <- pieceP
  columnP
  a <- astP
  pure $ AstUnOp p a

parenP :: Paren -> PP ()
parenP p =
  void $
    part
      ( \case
          PartParen p' -> p' == p
          PartSpace {} -> False
          PartColumn {} -> False
          PartPiece {} -> False
          PartBinOp {} -> False
      )

columnP :: PP ()
columnP =
  void $
    part
      ( \case
          PartColumn -> True
          PartParen {} -> False
          PartSpace {} -> False
          PartPiece {} -> False
          PartBinOp {} -> False
      )

spaceP :: PP ()
spaceP =
  void $
    part
      ( \case
          PartSpace -> True
          PartParen {} -> False
          PartColumn {} -> False
          PartPiece {} -> False
          PartBinOp {} -> False
      )

type EntryFilter = Filter (Path Rel File, ForestCursor Entry)

type ProjectFilter = Filter (Path Rel File)

forestCursorCurrent :: ForestCursor a -> a
forestCursorCurrent fc = fc ^. forestCursorSelectedTreeL . treeCursorCurrentL

forestCursorChildren :: ForestCursor a -> [ForestCursor a]
forestCursorChildren a =
  mapMaybe
    (\i -> a & forestCursorSelectBelowAtPos i)
    ( let CNode _ cf = rebuildTreeCursor $ a ^. forestCursorSelectedTreeL
       in [0 .. length (rebuildCForest cf) - 1]
    )

forestCursorLevel :: ForestCursor a -> Word
forestCursorLevel fc = go' $ fc ^. forestCursorSelectedTreeL
  where
    go' tc =
      case tc ^. treeCursorAboveL of
        Nothing -> 0
        Just tc' -> 1 + goA' tc'
    goA' ta =
      case treeAboveAbove ta of
        Nothing -> 0
        Just ta' -> 1 + goA' ta'

data Filter a where
  FilterFile :: !(Path Rel File) -> Filter (Path Rel File)
  -- Parsing filters
  FilterPropertyTime :: !(Filter (Maybe Time)) -> Filter PropertyValue
  -- Entry mapping filters
  FilterEntryHeader :: !(Filter Header) -> Filter Entry
  FilterEntryTodoState :: !(Filter (Maybe TodoState)) -> Filter Entry
  FilterEntryProperties :: !(Filter (Map PropertyName PropertyValue)) -> Filter Entry
  FilterEntryTags :: !(Filter (Set Tag)) -> Filter Entry
  -- Cursor-related filters
  FilterWithinCursor :: !(Filter a) -> Filter (ForestCursor a)
  FilterLevel :: !Word -> Filter (ForestCursor a)
  FilterParent :: !(Filter (ForestCursor a)) -> Filter (ForestCursor a)
  FilterAncestor :: !(Filter (ForestCursor a)) -> Filter (ForestCursor a)
  FilterChild :: !(Filter (ForestCursor a)) -> Filter (ForestCursor a)
  FilterLegacy :: !(Filter (ForestCursor a)) -> Filter (ForestCursor a)
  -- List filters
  FilterAny :: !(Filter a) -> Filter (Set a)
  FilterAll :: !(Filter a) -> Filter (Set a)
  -- Map filters
  FilterMapHas :: (Validity k, NFData k, Show k, Ord k, FilterArgument k) => !k -> Filter (Map k v)
  FilterMapVal ::
    (Validity k, NFData k, Show k, Ord k, FilterArgument k) =>
    !k ->
    !(Filter (Maybe v)) ->
    Filter (Map k v)
  -- Tuple filters
  FilterFst :: !(Filter a) -> Filter (a, b)
  FilterSnd :: !(Filter b) -> Filter (a, b)
  -- Maybe filters
  FilterMaybe :: !Bool -> !(Filter a) -> Filter (Maybe a)
  -- Comparison filters
  FilterSub ::
    (Validity a, NFData a, Show a, Ord a, FilterArgument a, FilterSubString a) =>
    !a ->
    Filter a
  FilterOrd ::
    (Validity a, NFData a, Show a, Ord a, FilterArgument a, FilterOrd a) =>
    !Comparison ->
    !a ->
    Filter a
  -- Boolean filters
  FilterNot :: !(Filter a) -> Filter a
  FilterAnd :: !(Filter a) -> !(Filter a) -> Filter a
  FilterOr :: !(Filter a) -> !(Filter a) -> Filter a

instance NFData (Filter a) where
  rnf =
    \case
      FilterFile f -> rnf f
      FilterPropertyTime f' -> rnf f'
      FilterEntryHeader f' -> rnf f'
      FilterEntryTodoState f' -> rnf f'
      FilterEntryProperties f' -> rnf f'
      FilterEntryTags f' -> rnf f'
      FilterWithinCursor f' -> rnf f'
      FilterLevel w -> rnf w
      FilterParent f' -> rnf f'
      FilterAncestor f' -> rnf f'
      FilterChild f' -> rnf f'
      FilterLegacy f' -> rnf f'
      FilterAny f' -> rnf f'
      FilterAll f' -> rnf f'
      FilterMapHas k -> rnf k
      FilterMapVal k mf -> deepseq k $ rnf mf
      FilterFst f' -> rnf f'
      FilterSnd f' -> rnf f'
      FilterMaybe b f' -> seq b $ rnf f'
      FilterSub a -> rnf a
      FilterOrd o a -> seq o $ rnf a
      FilterNot f' -> rnf f'
      FilterAnd f1 f2 -> deepseq f1 $ rnf f2
      FilterOr f1 f2 -> deepseq f1 $ rnf f2

class FilterSubString a where
  filterSubString :: a -> a -> Bool

instance FilterSubString Header where
  filterSubString = T.isInfixOf `on` renderArgument

instance FilterSubString TodoState where
  filterSubString = T.isInfixOf `on` renderArgument

instance FilterSubString PropertyValue where
  filterSubString = T.isInfixOf `on` renderArgument

instance FilterSubString Tag where
  filterSubString = T.isInfixOf `on` renderArgument

class FilterOrd a

instance FilterOrd Time

instance FilterOrd Timestamp

class FilterArgument a where
  renderArgument :: a -> Text
  parseArgument :: Text -> Either FilterArgumentParseError a

data FilterArgumentParseError
  = FilterArgumentParseErrorBool !Text
  | FilterArgumentParseErrorWord !Text
  | FilterArgumentParseErrorComparison !ComparisonParseError
  | FilterArgumentParseErrorRelFile !Text
  | FilterArgumentParseErrorInvalid ![ValidationChain]
  | FilterArgumentParseErrorTimestamp !TimeParseError
  | FilterArgumentParseErrorTime !(MP.ParseErrorBundle Text Void)
  deriving (Show, Eq)

renderFilterArgumentParseError :: FilterArgumentParseError -> String
renderFilterArgumentParseError = \case
  FilterArgumentParseErrorBool _ -> "Invalid bool"
  FilterArgumentParseErrorWord _ -> "Invalid word"
  FilterArgumentParseErrorComparison err -> renderComparisonParseError err
  FilterArgumentParseErrorRelFile t -> show @PathException (InvalidRelFile (T.unpack t))
  FilterArgumentParseErrorInvalid err -> renderValidationChains err
  FilterArgumentParseErrorTimestamp err -> renderTimeParseError err
  FilterArgumentParseErrorTime err -> MP.errorBundlePretty err

parseArgumentPiece :: (FilterArgument a) => Piece -> Either FilterArgumentParseError a
parseArgumentPiece = parseArgument . unPiece

instance FilterArgument Bool where
  renderArgument = T.pack . show @Bool
  parseArgument =
    \case
      "true" -> pure True
      "false" -> pure False
      "True" -> pure True
      "False" -> pure False
      t -> Left $ FilterArgumentParseErrorBool t

instance FilterArgument Word where
  renderArgument = T.pack . show @Word
  parseArgument t = maybe (Left $ FilterArgumentParseErrorWord t) Right $ readMaybe $ T.unpack t

instance FilterArgument Comparison where
  renderArgument = renderComparison
  parseArgument = left FilterArgumentParseErrorComparison . parseComparison

instance FilterArgument (Path Rel File) where
  renderArgument = T.pack . fromRelFile
  parseArgument t = maybe (Left $ FilterArgumentParseErrorRelFile t) Right $ parseRelFile $ T.unpack t

instance FilterArgument Header where
  renderArgument = unHeader
  parseArgument = left FilterArgumentParseErrorInvalid . parseHeader

instance FilterArgument TodoState where
  renderArgument = unTodoState
  parseArgument = left FilterArgumentParseErrorInvalid . parseTodoState

instance FilterArgument PropertyName where
  renderArgument = unPropertyName
  parseArgument = left FilterArgumentParseErrorInvalid . parsePropertyName

instance FilterArgument PropertyValue where
  renderArgument = unPropertyValue
  parseArgument = left FilterArgumentParseErrorInvalid . parsePropertyValue

instance FilterArgument TimestampName where
  renderArgument = unTimestampName
  parseArgument = left FilterArgumentParseErrorInvalid . parseTimestampName

instance FilterArgument Timestamp where
  renderArgument = timestampText
  parseArgument = left FilterArgumentParseErrorTimestamp . parseTimestampText

instance FilterArgument Tag where
  renderArgument = unTag
  parseArgument = left FilterArgumentParseErrorInvalid . parseTag

instance FilterArgument Time where
  renderArgument = renderTimeShort
  parseArgument = left FilterArgumentParseErrorTime . parseTime

instance Validity (Filter a) where
  -- [allow:HsValidateExtendsGeneric] Filter is a GADT, so it has no Generic instance to validate with.
  validate f =
    let validateArgumentStr s = decorateList s validateRestrictedChar
        validateArgument a =
          mconcat
            [ validate a,
              declare "The argument is not empty" $ not $ T.null $ renderArgument a,
              decorate "The characters are extra restricted" $
                decorateList (T.unpack $ renderArgument a) validateExtraRestrictedChar
            ]
     in case f of
          FilterFile s ->
            mconcat
              [ validate s,
                declare "The argument is not empty" $ not $ null $ fromRelFile s,
                decorate "The characters are restricted" $ validateArgumentStr $ fromRelFile s
              ]
          FilterPropertyTime f' -> validate f'
          FilterEntryHeader f' -> validate f'
          FilterEntryTodoState f' -> validate f'
          FilterEntryProperties f' -> validate f'
          FilterEntryTags f' -> validate f'
          FilterWithinCursor f' -> validate f'
          FilterLevel w -> validate w
          FilterParent f' -> validate f'
          FilterAncestor f' -> validate f'
          FilterChild f' -> validate f'
          FilterLegacy f' -> validate f'
          FilterAny f' -> validate f'
          FilterAll f' -> validate f'
          FilterMapHas a -> mconcat [validate a, validateArgument a]
          FilterMapVal a f' -> mconcat [validate a, validateArgument a, validate f']
          FilterFst f' -> validate f'
          FilterSnd f' -> validate f'
          FilterMaybe b f' -> mconcat [validate b, validate f']
          FilterSub a -> mconcat [validateArgument a]
          FilterOrd o a -> mconcat [validate o, validateArgument a]
          FilterNot f' -> validate f'
          FilterAnd f1 f2 -> mconcat [validate f1, validate f2]
          FilterOr f1 f2 -> mconcat [validate f1, validate f2]

deriving instance Show (Filter a)

deriving instance Eq (Filter a)

deriving instance Ord (Filter a)

instance HasCodec (Filter (Path Rel File, ForestCursor Entry)) where
  codec =
    named
      "EntryFilter"
      ( bimapCodec
          (left (T.unpack . prettyFilterParseError) . parseEntryFilter)
          renderFilterExplicit
          codec
          <??> entryFilterDocs
      )

entryFilterDocs :: [Text]
entryFilterDocs =
  [ "A filter is a string of one of the following forms:",
    ""
  ]
    <> entryFilterFormsDocs

entryFilterFormsDocs :: [Text]
entryFilterFormsDocs =
  [ "tag:<tag>",
    "state:<state>",
    "file:<file>",
    "level:<level>",
    "header:<header>",
    "property:<property-name>",
    "property:<property-name>:<property-value>",
    "property:<property-name>:time:<comparison>:<time>",
    "parent:<filter>",
    "ancestor:<filter>",
    "child:<filter>",
    "legacy:<filter>",
    "not:<filter>",
    "(<filter> and <filter>)",
    "(<filter> or <filter>)"
  ]

entryFilterExamples :: [(Text, Path Rel File, EntryFilter)]
entryFilterExamples =
  [ ( "Select entries that have the 'online' tag:",
      [relfile|tag-online|],
      FilterSnd $ FilterWithinCursor $ FilterEntryTags $ FilterAny $ FilterSub $ Tag "online"
    ),
    ( "Select entries whose state is 'TODO':",
      [relfile|state-todo|],
      FilterSnd $ FilterWithinCursor $ FilterEntryTodoState $ FilterMaybe False $ FilterSub "TODO"
    ),
    ( "Select entries in a file whose filepath contains 'my-client.smos' as a substring:",
      [relfile|file-my-client|],
      FilterFst $ FilterFile [relfile|my-client.smos|]
    ),
    ( "Select entries on the fifth level in their file, down from the root:",
      [relfile|level-5|],
      FilterSnd $ FilterLevel 5
    ),
    ( "Select entries that contain the substring 'find' in their header:",
      [relfile|header-find|],
      FilterSnd $ FilterWithinCursor $ FilterEntryHeader $ FilterSub $ Header "find"
    ),
    ( "Select entries that have an 'effort' property:",
      [relfile|property-effort-has|],
      FilterSnd $ FilterWithinCursor $ FilterEntryProperties $ FilterMapHas "effort"
    ),
    ( "Select entries that have an 'effort' property that contains 'high' as a substring:",
      [relfile|property-effort-high|],
      FilterSnd $ FilterWithinCursor $ FilterEntryProperties $ FilterMapVal "property" $ FilterMaybe False $ FilterSub "high'"
    ),
    ( "Select entries that have a 'timewindow' property that, when interpreted as an amount of time, is less than two hours:",
      [relfile|property-time-lt|],
      FilterSnd $
        FilterWithinCursor $
          FilterEntryProperties $
            FilterMapVal "timewindow" $
              FilterMaybe False $
                FilterPropertyTime $
                  FilterMaybe False $
                    FilterOrd ComparisonLTC $
                      TimeHours 2
    ),
    ( "Select entries whose parent have a 'work' tag:",
      [relfile|tag-work|],
      FilterSnd $ FilterParent $ FilterWithinCursor $ FilterEntryTags $ FilterAny $ FilterSub "work"
    ),
    ( "Select entries that have an ancestor whose state is 'DONE':",
      [relfile|state-done|],
      FilterSnd $ FilterAncestor $ FilterWithinCursor $ FilterEntryTodoState $ FilterMaybe False $ FilterSub "DONE"
    ),
    ( "Select entries that have a child that has a 'work' tag:",
      [relfile|child-tag-work|],
      FilterSnd $ FilterChild $ FilterWithinCursor $ FilterEntryTags $ FilterAny $ FilterSub "work"
    ),
    ( "Select entries that whose legacy contains a child whose state is 'DONE':",
      [relfile|legacy-state-done|],
      FilterSnd $ FilterLegacy $ FilterWithinCursor $ FilterEntryTodoState $ FilterMaybe False $ FilterSub "DONE"
    ),
    ( "Select entries that do _not_ have a 'work' tag:",
      [relfile|not-tag-work|],
      FilterSnd $ FilterWithinCursor $ FilterNot $ FilterEntryTags $ FilterAny $ FilterSub "work"
    ),
    ( "Select entries that have a 'work' tag _and_ also have the state 'NEXT':",
      [relfile|tag-work-and-state-next|],
      FilterSnd $
        FilterWithinCursor $
          FilterAnd
            (FilterEntryTags $ FilterAny $ FilterSub "work")
            (FilterEntryTodoState $ FilterMaybe False $ FilterSub "NEXT")
    ),
    ( "Select entries that are a root in their file _or_ have the state 'DONE':",
      [relfile|root-or-state-done|],
      FilterSnd $
        FilterOr
          (FilterLevel 0)
          (FilterWithinCursor $ FilterEntryTodoState $ FilterMaybe False $ FilterSub "DONE")
    )
  ]

deriving via (Autodocodec (Filter (Path Rel File, ForestCursor Entry))) instance ToJSON (Filter (Path Rel File, ForestCursor Entry))

deriving via (Autodocodec (Filter (Path Rel File, ForestCursor Entry))) instance FromJSON (Filter (Path Rel File, ForestCursor Entry))

foldFilterAnd :: NonEmpty (Filter a) -> Filter a
foldFilterAnd (f :| fs) = foldl' FilterAnd f fs

foldFilterOr :: NonEmpty (Filter a) -> Filter a
foldFilterOr (f :| fs) = foldl' FilterOr f fs

filterPredicate :: Filter a -> a -> Bool
filterPredicate = go
  where
    go :: forall a. Filter a -> a -> Bool
    go f a =
      let goF f' = go f' a
          goProj :: forall b. (a -> b) -> Filter b -> Bool
          goProj func f' = go f' $ func a
       in case f of
            FilterFile rp -> fromRelFile rp `isInfixOf` fromRelFile a
            -- Parsing filters
            FilterPropertyTime f' -> goProj (time . unPropertyValue) f'
            -- Entry mapping filters
            FilterEntryHeader f' -> goProj entryHeader f'
            FilterEntryTodoState f' -> goProj entryState f'
            FilterEntryProperties f' -> goProj entryProperties f'
            FilterEntryTags f' -> goProj entryTags f'
            -- Cursor-related filters
            FilterWithinCursor f' -> go f' (forestCursorCurrent a)
            FilterLevel l -> l == forestCursorLevel a
            FilterAncestor f' ->
              maybe False (\fc_ -> go f' fc_ || go f fc_) (forestCursorSelectAbove a) || go f' a
            FilterLegacy f' ->
              any (\fc_ -> go f' fc_ || go f fc_) (forestCursorChildren a) || go f' a
            FilterParent f' -> maybe False (go f') (forestCursorSelectAbove a)
            FilterChild f' -> any (go f') (forestCursorChildren a)
            -- List filters
            FilterAny f' -> any (go f') a
            FilterAll f' -> all (go f') a
            -- Map filters
            FilterMapHas k -> M.member k a
            FilterMapVal k f' -> goProj (M.lookup k) f'
            -- Tuple filters
            FilterFst f' -> goProj fst f'
            FilterSnd f' -> goProj snd f'
            -- Maybe filters
            FilterMaybe b f' -> maybe b (go f') a
            -- Comparison filters
            FilterSub t -> t `filterSubString` a
            FilterOrd o a' -> comparisonFunc o a a'
            -- Boolean filters
            FilterNot f' -> not $ goF f'
            FilterAnd f1 f2 -> goF f1 && goF f2
            FilterOr f1 f2 -> goF f1 || goF f2

renderFilter :: Filter a -> Text
renderFilter = renderParts . renderAstParts . renderFilterAst

renderFilterAst :: Filter a -> Ast
renderFilterAst = go
  where
    go :: Filter a -> Ast
    go =
      let pa :: (FilterArgument a) => a -> Ast
          pa a = AstPiece $ Piece $ renderArgument a
          paa :: (FilterArgument a) => a -> Ast -> Ast
          paa a = AstUnOp (Piece $ renderArgument a)
          pkw :: KeyWord -> Ast -> Ast
          pkw kw = AstUnOp (Piece $ renderKeyWord kw)
          kwa :: KeyWord -> Filter a -> Ast
          kwa kw f' = pkw kw $ go f'
          kwp :: (FilterArgument a) => KeyWord -> a -> Ast
          kwp kw a = pkw kw $ pa a
          kwb :: Filter a -> BinOp -> Filter a -> Ast
          kwb f1 bo f2 = AstBinOp (go f1) bo (go f2)
       in \case
            FilterFile rp -> kwp KeyWordFile rp
            FilterPropertyTime f' -> kwa KeyWordTime f'
            FilterEntryHeader f' -> kwa KeyWordHeader f'
            FilterEntryTodoState f' -> kwa KeyWordTodoState f'
            FilterEntryProperties f' -> kwa KeyWordProperties f'
            FilterEntryTags f' -> kwa KeyWordTags f'
            FilterWithinCursor f' -> go f'
            FilterLevel l -> kwp KeyWordLevel l
            FilterAncestor f' -> kwa KeyWordAncestor f'
            FilterLegacy f' -> kwa KeyWordLegacy f'
            FilterParent f' -> kwa KeyWordParent f'
            FilterChild f' -> kwa KeyWordChild f'
            FilterAny f' -> go f'
            FilterAll f' -> kwa KeyWordAll f'
            FilterMapHas k -> pa k
            FilterMapVal k f' -> paa k $ go f'
            FilterFst f' -> go f'
            FilterSnd f' -> go f'
            FilterMaybe False f' -> go f'
            FilterMaybe b f' -> pkw KeyWordMaybe $ paa b $ go f'
            FilterSub t -> pa t
            FilterOrd o a -> paa o $ pa a
            FilterNot f' -> kwa KeyWordNot f'
            FilterOr f1 f2 -> kwb f1 BinOpOr f2
            FilterAnd f1 f2 -> kwb f1 BinOpAnd f2

renderFilterExplicit :: Filter a -> Text
renderFilterExplicit = renderParts . renderAstParts . renderFilterAstExplicit

renderFilterAstExplicit :: Filter a -> Ast
renderFilterAstExplicit = go
  where
    go :: Filter a -> Ast
    go =
      let pa :: (FilterArgument a) => a -> Ast
          pa a = AstPiece $ Piece $ renderArgument a
          paa :: (FilterArgument a) => a -> Ast -> Ast
          paa a = AstUnOp (Piece $ renderArgument a)
          pkw :: KeyWord -> Ast -> Ast
          pkw kw = AstUnOp (Piece $ renderKeyWord kw)
          kwa :: KeyWord -> Filter a -> Ast
          kwa kw f' = pkw kw $ go f'
          kwp :: (FilterArgument a) => KeyWord -> a -> Ast
          kwp kw a = pkw kw $ pa a
          kwb :: Filter a -> BinOp -> Filter a -> Ast
          kwb f1 bo f2 = AstBinOp (go f1) bo (go f2)
       in \case
            FilterFile rp -> kwp KeyWordFile rp
            FilterPropertyTime f' -> kwa KeyWordTime f'
            FilterEntryHeader f' -> kwa KeyWordHeader f'
            FilterEntryTodoState f' -> kwa KeyWordTodoState f'
            FilterEntryProperties f' -> kwa KeyWordProperties f'
            FilterEntryTags f' -> kwa KeyWordTags f'
            FilterWithinCursor f' -> kwa KeyWordCursor f'
            FilterLevel l -> kwp KeyWordLevel l
            FilterAncestor f' -> kwa KeyWordAncestor f'
            FilterLegacy f' -> kwa KeyWordLegacy f'
            FilterParent f' -> kwa KeyWordParent f'
            FilterChild f' -> kwa KeyWordChild f'
            FilterAny f' -> kwa KeyWordAny f'
            FilterAll f' -> kwa KeyWordAll f'
            FilterMapHas k -> pkw KeyWordHas $ pa k
            FilterMapVal k f' -> pkw KeyWordVal $ paa k $ go f'
            FilterFst f' -> kwa KeyWordFst f'
            FilterSnd f' -> kwa KeyWordSnd f'
            FilterMaybe b f' -> pkw KeyWordMaybe $ paa b $ go f'
            FilterSub t -> kwp KeyWordSub t
            FilterOrd o a -> pkw KeyWordOrd $ paa o $ pa a
            FilterNot f' -> kwa KeyWordNot f'
            FilterOr f1 f2 -> kwb f1 BinOpOr f2
            FilterAnd f1 f2 -> kwb f1 BinOpAnd f2

data FilterParseError
  = FilterParseErrorTokenisation !ParseError
  | FilterParseErrorParsing !ParseError
  | FilterParseErrorTypeChecking !FilterTypeError
  deriving (Show)

prettyFilterParseError :: FilterParseError -> Text
prettyFilterParseError =
  \case
    FilterParseErrorTokenisation pe -> T.pack $ show @ParseError pe
    FilterParseErrorParsing pe -> T.pack $ show @ParseError pe
    FilterParseErrorTypeChecking te -> prettyFilterTypeError te

parseEntryFilter :: Text -> Either FilterParseError EntryFilter
parseEntryFilter = parseTextFilter parseEntryFilterAst

parseProjectFilter :: Text -> Either FilterParseError ProjectFilter
parseProjectFilter = parseTextFilter parseProjectFilterAst

parseTextFilter :: TC a -> Text -> Either FilterParseError a
parseTextFilter tc t = do
  ps <- left FilterParseErrorTokenisation $ parseParts t
  ast <- left FilterParseErrorParsing $ parseAstParts ps
  left FilterParseErrorTypeChecking $ tc ast

data FilterTypeError
  = FilterTypeErrorFTEPieceExpected !Ast
  | FilterTypeErrorFTEUnOpExpected !Ast
  | FilterTypeErrorFTEKeyWordExpected !Piece
  | FilterTypeErrorFTEThisKeyWordExpected ![KeyWord] !KeyWord -- Expected, actual
  | FilterTypeErrorFTEArgumentExpected !Piece !FilterArgumentParseError
  | FilterTypeErrorFTENoChoices
  deriving (Show)

prettyFilterTypeError :: FilterTypeError -> Text
prettyFilterTypeError =
  T.pack . \case
    FilterTypeErrorFTEPieceExpected ast ->
      unlines
        [ "Expected a piece, but got a different AST instead: ",
          ppShow @Ast ast
        ]
    FilterTypeErrorFTEUnOpExpected ast ->
      unlines
        [ "Expected a unary operation, but got a different AST instead: ",
          ppShow @Ast ast
        ]
    FilterTypeErrorFTEKeyWordExpected piece ->
      unlines
        [ "Expected a keyword, but this piece failed to parse as one:",
          ppShow @Piece piece
        ]
    FilterTypeErrorFTEThisKeyWordExpected expected actual ->
      unlines $
        concat
          [ ["Expected one of these keywords:"],
            map (ppShow @KeyWord) expected,
            ["but got this one instead:", ppShow @KeyWord actual]
          ]
    FilterTypeErrorFTEArgumentExpected piece err ->
      unlines
        [ unwords
            [ "Expected an argument, but this piece failed to parse as one:",
              ppShow @Piece piece
            ],
          renderFilterArgumentParseError err
        ]
    FilterTypeErrorFTENoChoices -> "No choices leftover."

type TCE a = Either FilterTypeError a

type TC a = Ast -> TCE a

parseEntryFilterAst :: Ast -> Either FilterTypeError EntryFilter
parseEntryFilterAst = tcTupleFilter tcFilePathFilter (tcForestCursorFilter tcEntryFilter)

parseProjectFilterAst :: Ast -> Either FilterTypeError ProjectFilter
parseProjectFilterAst = tcFilePathFilter

tcPiece :: (Piece -> TCE a) -> TC a
tcPiece func =
  \case
    AstPiece p -> func p
    ast@(AstBinOp {}) -> Left $ FilterTypeErrorFTEPieceExpected ast
    ast@(AstUnOp {}) -> Left $ FilterTypeErrorFTEPieceExpected ast

tcArgumentPiece :: (FilterArgument a) => (a -> TCE b) -> TC b
tcArgumentPiece func =
  tcPiece $ \p ->
    case parseArgumentPiece p of
      Right a -> func a
      Left s -> Left $ FilterTypeErrorFTEArgumentExpected p s

tcUnOp :: (Piece -> TC a) -> TC a
tcUnOp func =
  \case
    AstUnOp p a -> func p a
    ast@(AstBinOp {}) -> Left $ FilterTypeErrorFTEUnOpExpected ast
    ast@(AstPiece {}) -> Left $ FilterTypeErrorFTEUnOpExpected ast

tcArgumentOp :: (FilterArgument a) => (a -> TC b) -> TC b
tcArgumentOp func =
  tcUnOp $ \p a ->
    case parseArgumentPiece p of
      Right arg -> func arg a
      Left err -> Left $ FilterTypeErrorFTEArgumentExpected p err

tcKeyWord :: (KeyWord -> TCE a) -> Piece -> TCE a
tcKeyWord func p =
  case parseKeywordPiece p of
    Just kw -> func kw
    Nothing -> Left $ FilterTypeErrorFTEKeyWordExpected p

tcKeyWordOp :: (KeyWord -> TC a) -> TC a
tcKeyWordOp func = tcUnOp $ \p a -> flip tcKeyWord p $ \kw -> func kw a

tcThisKeyWordOp :: KeyWord -> TC a -> TC a
tcThisKeyWordOp kw' func =
  tcKeyWordOp $ \kw a ->
    if kw == kw'
      then func a
      else Left $ FilterTypeErrorFTEThisKeyWordExpected [kw'] kw

tcWithTopLevelBranches :: TC (Filter a) -> TC (Filter a)
tcWithTopLevelBranches func ast =
  case ast of
    AstBinOp a1 bo a2 ->
      let f = tcWithTopLevelBranches func
       in case bo of
            BinOpAnd -> FilterAnd <$> f a1 <*> f a2
            BinOpOr -> FilterOr <$> f a1 <*> f a2
    AstUnOp p a ->
      case parseKeywordPiece p of
        Just KeyWordNot -> FilterNot <$> tcWithTopLevelBranches func a
        _ -> func ast
    AstPiece {} -> func ast

tcFilePathFilter :: TC (Filter (Path Rel File))
tcFilePathFilter = tcWithTopLevelBranches $
  tcThisKeyWordOp KeyWordFile $
    tcPiece $ \p2 ->
      case parseArgumentPiece p2 of
        Right rp -> Right $ FilterFile rp
        Left err -> Left $ FilterTypeErrorFTEArgumentExpected p2 err

tcSub :: (Validity a, NFData a, Show a, Ord a, FilterArgument a, FilterSubString a) => TC (Filter a)
tcSub =
  let subTC = fmap FilterSub . tcArgumentPiece pure
   in tcChoices [tcThisKeyWordOp KeyWordSub subTC, subTC]

tcOrd :: (Validity a, NFData a, Show a, Ord a, FilterArgument a, FilterOrd a) => TC (Filter a)
tcOrd =
  let ordTC =
        tcArgumentOp $ \comparison ->
          tcArgumentPiece $ \arg ->
            pure $ FilterOrd comparison arg
   in tcChoices
        [ tcThisKeyWordOp KeyWordOrd ordTC,
          ordTC
        ]

tcTimeFilter :: TC (Filter Time)
tcTimeFilter = tcWithTopLevelBranches tcOrd

tcTagFilter :: TC (Filter Tag)
tcTagFilter = tcWithTopLevelBranches tcSub

tcHeaderFilter :: TC (Filter Header)
tcHeaderFilter = tcWithTopLevelBranches tcSub

tcTodoStateFilter :: TC (Filter TodoState)
tcTodoStateFilter = tcWithTopLevelBranches tcSub

tcMaybeFilter :: TC (Filter a) -> TC (Filter (Maybe a))
tcMaybeFilter tc =
  tcWithTopLevelBranches $
    tcChoices
      [ tcThisKeyWordOp KeyWordMaybe $
          tcArgumentOp $ \b a ->
            FilterMaybe b <$> tc a,
        fmap (FilterMaybe False) . tc
      ]

tcPropertyValueFilter :: TC (Filter PropertyValue)
tcPropertyValueFilter =
  tcWithTopLevelBranches $
    tcChoices
      [ tcThisKeyWordOp KeyWordTime $ fmap FilterPropertyTime . tcMaybeFilter tcTimeFilter,
        tcSub
      ]

tcMapFilter ::
  (Validity k, NFData k, Show k, Ord k, FilterArgument k) =>
  TC (Filter v) ->
  TC (Filter (Map k v))
tcMapFilter func =
  tcWithTopLevelBranches $
    tcChoices $
      let valTC = tcArgumentOp $ \arg1 -> fmap (FilterMapVal arg1) . tcMaybeFilter func
          hasTC = tcArgumentPiece $ \arg -> pure $ FilterMapHas arg
       in [ tcKeyWordOp $ \kw ->
              case kw of
                KeyWordVal -> valTC
                KeyWordHas -> hasTC
                KeyWordFile {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordTime {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordHeader {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordTodoState {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordProperties {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordTags {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordCursor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordLevel {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordParent {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordAncestor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordChild {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordLegacy {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordAny {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordAll {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordFst {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordSnd {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordMaybe {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordSub {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordOrd {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw
                KeyWordNot {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordVal, KeyWordHas] kw,
            valTC,
            hasTC
          ]

tcPropertiesFilter :: TC (Filter (Map PropertyName PropertyValue))
tcPropertiesFilter = tcMapFilter tcPropertyValueFilter

tcSetFilter :: TC (Filter a) -> TC (Filter (Set a))
tcSetFilter func =
  tcWithTopLevelBranches $
    tcChoices $
      let anyTC = fmap FilterAny . func
          allTC = fmap FilterAll . func
       in [ tcKeyWordOp $ \kw ->
              case kw of
                KeyWordAny -> anyTC
                KeyWordAll -> allTC
                KeyWordFile {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordTime {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordHeader {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordTodoState {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordProperties {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordTags {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordCursor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordLevel {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordParent {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordAncestor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordChild {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordLegacy {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordHas {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordVal {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordFst {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordSnd {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordMaybe {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordSub {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordOrd {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw
                KeyWordNot {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordAny, KeyWordAll] kw,
            anyTC
          ]

tcTagsFilter :: TC (Filter (Set Tag))
tcTagsFilter = tcSetFilter tcTagFilter

tcEntryFilter :: TC (Filter Entry)
tcEntryFilter =
  tcWithTopLevelBranches $
    tcKeyWordOp $ \kw ->
      case kw of
        KeyWordHeader -> fmap FilterEntryHeader . tcHeaderFilter
        KeyWordTodoState -> fmap FilterEntryTodoState . tcMaybeFilter tcTodoStateFilter
        KeyWordProperties -> fmap FilterEntryProperties . tcPropertiesFilter
        KeyWordTags -> fmap FilterEntryTags . tcTagsFilter
        KeyWordFile {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordTime {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordCursor {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordLevel {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordParent {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordAncestor {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordChild {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordLegacy {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordAny {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordAll {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordHas {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordVal {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordFst {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordSnd {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordMaybe {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordSub {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordOrd {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw
        KeyWordNot {} ->
          const $
            Left $
              FilterTypeErrorFTEThisKeyWordExpected [KeyWordHeader, KeyWordTodoState, KeyWordProperties, KeyWordTags] kw

tcForestCursorFilter :: TC (Filter a) -> TC (Filter (ForestCursor a))
tcForestCursorFilter tc =
  tcWithTopLevelBranches $
    tcChoices $
      let withinCursorTC = fmap FilterWithinCursor . tc
       in [ tcKeyWordOp $ \kw ->
              case kw of
                KeyWordParent -> fmap FilterParent . tcForestCursorFilter tc
                KeyWordAncestor -> fmap FilterAncestor . tcForestCursorFilter tc
                KeyWordChild -> fmap FilterChild . tcForestCursorFilter tc
                KeyWordLegacy -> fmap FilterLegacy . tcForestCursorFilter tc
                KeyWordLevel -> fmap FilterLevel . tcArgumentPiece pure
                KeyWordCursor -> withinCursorTC
                KeyWordFile {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordTime {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordHeader {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordTodoState {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordProperties {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordTags {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordAny {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordAll {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordHas {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordVal {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordFst {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordSnd {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordMaybe {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordSub {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordOrd {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw
                KeyWordNot {} ->
                  const $
                    Left $
                      FilterTypeErrorFTEThisKeyWordExpected
                        [ KeyWordParent,
                          KeyWordAncestor,
                          KeyWordChild,
                          KeyWordLegacy,
                          KeyWordLevel,
                          KeyWordCursor
                        ]
                        kw,
            withinCursorTC
          ]

tcTupleFilter :: TC (Filter a) -> TC (Filter b) -> TC (Filter (a, b))
tcTupleFilter tc1 tc2 =
  tcWithTopLevelBranches $
    let fstTC = fmap FilterFst . tc1
        sndTC = fmap FilterSnd . tc2
     in tcChoices
          [ tcKeyWordOp $ \kw ->
              case kw of
                KeyWordFst -> fstTC
                KeyWordSnd -> sndTC
                KeyWordFile {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordTime {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordHeader {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordTodoState {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordProperties {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordTags {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordCursor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordLevel {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordParent {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordAncestor {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordChild {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordLegacy {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordAny {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordAll {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordHas {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordVal {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordMaybe {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordSub {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordOrd {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw
                KeyWordNot {} -> const $ Left $ FilterTypeErrorFTEThisKeyWordExpected [KeyWordFst, KeyWordSnd] kw,
            fstTC,
            sndTC
          ]

tcChoices :: [TC a] -> TC a
tcChoices = \case
  [] -> const $ Left FilterTypeErrorFTENoChoices
  [tc] -> tc
  (tc : tcs) ->
    \ast ->
      case tc ast of
        Right r -> pure r
        Left _ -> tcChoices tcs ast
