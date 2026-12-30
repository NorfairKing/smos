{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Data.Types
  ( oldestParsableDataVersion,
    currentDataVersion,
    newestParsableDataVersion,
    Versioned (..),
    SmosFile (..),
    Forest,
    Tree (..),
    entryForestCodec,
    entryTreeCodec,
    Entry (..),
    newEntry,
    entryWithState,
    emptyEntry,
    Header (..),
    emptyHeader,
    header,
    parseHeader,
    validHeaderChar,
    validateHeaderChar,
    Contents (..),
    emptyContents,
    nullContents,
    contents,
    parseContents,
    validContentsChar,
    validateContentsChar,
    PropertyName (..),
    emptyPropertyName,
    propertyName,
    parsePropertyName,
    validPropertyNameChar,
    PropertyValue (..),
    emptyPropertyValue,
    propertyValue,
    parsePropertyValue,
    validPropertyValueChar,
    TodoState (..),
    todoState,
    parseTodoState,
    validTodoStateChar,
    validateTodoStateChar,
    StateHistory (..),
    StateHistoryEntry (..),
    compareStateHistoryEntryReverseChronologically,
    emptyStateHistory,
    nullStateHistory,
    Tag (..),
    emptyTag,
    tag,
    parseTag,
    validTagChar,
    validateTagChar,
    Logbook (..),
    emptyLogbook,
    nullLogbook,
    logbookOpen,
    logbookClosed,
    LogbookEntry (..),
    logbookEntryDiffTime,
    TimestampName (..),
    timestampName,
    parseTimestampName,
    emptyTimestampName,
    validTimestampNameChar,
    validateTimestampNameChar,
    Timestamp (..),
    timestampString,
    timestampText,
    timestampPrettyString,
    timestampPrettyText,
    parseTimestampString,
    parseTimestampText,
    timestampDay,
    timestampLocalTime,
    dayCodec,
    parseDayString,
    renderDayString,
    localTimeCodec,
    parseLocalTimeString,
    renderLocalTimeString,
    utctimeCodec,
    parseUTCTimeString,
    renderUTCTimeString,
    getLocalTime,
    parseTimeEither,
    TimeParseError (..),
    renderTimeParseError,
    mkImpreciseUTCTime,
    validateImpreciseUTCTime,
    mkImpreciseLocalTime,
    validateImpreciseLocalTime,
    mkImpreciseTimeOfDay,
    integerToPico,
    integerToNominalDiffTime,
    validateImpreciseTimeOfDay,
    parseTZLabel,
    TZLabelParseError (..),
    renderTZLabelParseError,
    renderValidationChains,
    renderTZLabel,
  )
where

import Autodocodec
import Autodocodec.Yaml
import Control.Applicative
import Control.Arrow (left)
import Control.DeepSeq
import Control.Exception (SomeException)
import Control.Monad
import Data.Aeson (FromJSON (..), FromJSONKey (..), ToJSON (..), ToJSONKey (..))
import qualified Data.Aeson as JSON
import Data.Char as Char
import Data.Fixed (Pico)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Ord
import Data.SemVer as Version
import Data.Set (Set)
import qualified Data.Set as S
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import Data.Time.Zones
import Data.Time.Zones.All
import Data.Tree
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Yaml.Builder (ToYaml (..))
import GHC.Generics (Generic)
import Lens.Micro ((^.))
import Path

oldestParsableDataVersion :: Version
oldestParsableDataVersion = version 0 0 0 [] []

currentDataVersion :: Version
currentDataVersion = version 2 0 0 [] []

newestParsableDataVersion :: Version
newestParsableDataVersion = version 2 0 0 [] []

instance Validity Version where
  -- [allow:HsValidateExtendsGeneric] Version is abstract and has no Generic instance to validate with.
  validate v =
    mconcat
      [ declare "The major version is not negative" $ v ^. Version.major >= 0,
        declare "The minor version is not negative" $ v ^. Version.minor >= 0,
        declare "The patch version is not negative" $ v ^. Version.patch >= 0,
        declare "The version renders to text that parses back to the same version" $ Version.fromText (Version.toText v) == Right v
      ]

deriving via (Autodocodec Version) instance ToJSON Version

deriving via (Autodocodec Version) instance FromJSON Version

deriving via (AutodocodecYaml Version) instance ToYaml Version

instance HasCodec Version where
  codec = named "Version" $ bimapCodec Version.fromText Version.toText codec

-- | A versioned value
data Versioned a = Versioned
  { versionedVersion :: !Version,
    versionedValue :: !a
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec (Versioned a))
  deriving (ToYaml) via (AutodocodecYaml (Versioned a))

instance (Validity a) => Validity (Versioned a)

instance (HasCodec a) => HasCodec (Versioned a) where
  codec =
    object "Versioned" $
      Versioned
        <$> requiredField "version" "version"
          .= versionedVersion
        <*> requiredField "value" "versioned value"
          .= versionedValue

newtype SmosFile = SmosFile
  { unSmosFile :: Forest Entry
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (ToJSON, FromJSON) via (Autodocodec SmosFile)
  deriving (ToYaml) via (AutodocodecYaml SmosFile)

instance Validity SmosFile

instance NFData SmosFile

instance HasCodec SmosFile where
  codec = named "SmosFile" $ dimapCodec SmosFile unSmosFile $ entryForestCodec "Entry" codec

entryTreeCodec :: (Eq a) => Text -> JSONCodec a -> JSONCodec (Tree a)
entryTreeCodec n c =
  named (T.pack (concat ["Tree ", T.unpack n])) $
    dimapCodec f g $
      eitherCodec
        -- We must use the object codec here as the left side, because whether
        -- the 'entry' key is in the object will determine whether we're
        -- parsing an entry or a forest.
        -- If we did it the other way around, then an entry tree object would
        -- look like an entry with all default values.
        ( object "Tree Entry" $
            Node
              <$> requiredFieldWith "entry" c "root"
                .= rootLabel
              <*> optionalFieldWithOmittedDefaultWith "forest" (entryForestCodec n c) [] "subforest"
                .= subForest
        )
        (c <?> "Leaf entry")
  where
    f = \case
      Right e -> Node e []
      Left tree -> tree
    g tree@(Node e subforest) = case subforest of
      [] -> Right e
      _ -> Left tree

entryForestCodec :: (Eq a) => Text -> JSONCodec a -> JSONCodec (Forest a)
entryForestCodec n c = named (T.pack (concat ["Forest ", T.unpack n])) $ listCodec $ entryTreeCodec n c

data Entry = Entry
  { entryHeader :: !Header,
    entryContents :: !(Maybe Contents),
    entryTimestamps :: !(Map TimestampName Timestamp), -- SCHEDULED, DEADLINE, etc.
    entryProperties :: !(Map PropertyName PropertyValue),
    -- [allow:CommentBareTodo] This lists example states rather than work to do.
    entryStateHistory :: !StateHistory, -- TODO, DONE, etc.
    entryTags :: !(Set Tag), -- '@home', 'toast', etc.
    entryLogbook :: !Logbook
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (ToJSON, FromJSON) via (Autodocodec Entry)
  deriving (ToYaml) via (AutodocodecYaml Entry)

instance Validity Entry

instance NFData Entry

instance HasCodec Entry where
  codec =
    named "Entry" $
      dimapCodec f g $
        eitherCodec (codec <?> "only a header") $
          object "Entry" $
            Entry
              <$> headerField
              <*> contentsField
              <*> timestampsField
              <*> propertiesField
              <*> stateHistoryField
              <*> tagsField
              <*> logbookField
    where
      headerField = requiredField "header" "header" .= entryHeader
      contentsField = optionalField "contents" "contents" .= entryContents
      timestampsField = optionalFieldWithOmittedDefault "timestamps" M.empty "timestamps" .= entryTimestamps
      propertiesField = optionalFieldWithOmittedDefault "properties" M.empty "properties" .= entryProperties
      stateHistoryField =
        dimapCodec
          (\(msh1, msh2) -> fromMaybe emptyStateHistory $ msh1 <|> msh2)
          (\sh -> if nullStateHistory sh then (Nothing, Nothing) else (Just sh, Nothing))
          ( (,)
              <$> oldStateHistoryField
                .= fst
              <*> newStateHistoryField
                .= snd
          )
          .= entryStateHistory
      newStateHistoryField = optionalField "history" "state history"
      oldStateHistoryField = optionalField "state-history" "state history (legacy key)"
      tagsField = optionalFieldWithOmittedDefault "tags" S.empty "tags" .= entryTags
      logbookField = optionalFieldWithOmittedDefault "logbook" emptyLogbook "logbook" .= entryLogbook
      f = \case
        Left h -> newEntry h
        Right e -> e
      g e@Entry {..} =
        if and
          [ isNothing entryContents,
            M.null entryTimestamps,
            M.null entryProperties,
            nullStateHistory entryStateHistory,
            null entryTags,
            entryLogbook == emptyLogbook
          ]
          then Left entryHeader
          else Right e

newEntry :: Header -> Entry
newEntry h =
  Entry
    { entryHeader = h,
      entryContents = Nothing,
      entryTimestamps = M.empty,
      entryProperties = M.empty,
      entryStateHistory = emptyStateHistory,
      entryTags = S.empty,
      entryLogbook = emptyLogbook
    }

entryWithState :: Header -> UTCTime -> TodoState -> Entry
entryWithState h time state =
  (newEntry h)
    { entryStateHistory =
        StateHistory
          [ StateHistoryEntry
              { stateHistoryEntryNewState = Just state,
                stateHistoryEntryTimestamp = time
              }
          ]
    }

emptyEntry :: Entry
emptyEntry = newEntry emptyHeader

newtype Header = Header
  { unHeader :: Text
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)
  deriving (FromJSON, ToJSON) via (Autodocodec Header)
  deriving (ToYaml) via (AutodocodecYaml Header)

instance Validity Header where
  validate x@(Header t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validateHeaderChar
      ]

instance NFData Header

instance HasCodec Header where
  codec =
    named "Header" $
      bimapCodec (left renderValidationChains . parseHeader) unHeader codec

emptyHeader :: Header
emptyHeader = Header ""

header :: Text -> Maybe Header
header = constructValid . Header

parseHeader :: Text -> Either [ValidationChain] Header
parseHeader = checkValidity . Header

validHeaderChar :: Char -> Bool
validHeaderChar = validationIsValid . validateHeaderChar

validateHeaderChar :: Char -> Validation
validateHeaderChar c =
  mconcat
    [ declare "The character is printable" $ isPrint c,
      declare "The character is not a newline" $ c /= '\n'
    ]

newtype Contents = Contents
  { unContents :: Text
  }
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (IsString)
  deriving (FromJSON, ToJSON) via (Autodocodec Contents)
  deriving (ToYaml) via (AutodocodecYaml Contents)

instance Validity Contents where
  validate x@(Contents t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validateContentsChar
      ]

instance NFData Contents

instance HasCodec Contents where
  codec =
    named "Contents" $
      bimapCodec (left renderValidationChains . parseContents) unContents codec

emptyContents :: Contents
emptyContents = Contents ""

nullContents :: Contents -> Bool
nullContents = (== emptyContents)

contents :: Text -> Maybe Contents
contents = constructValid . Contents

parseContents :: Text -> Either [ValidationChain] Contents
parseContents = checkValidity . Contents

validContentsChar :: Char -> Bool
validContentsChar = validationIsValid . validateContentsChar

validateContentsChar :: Char -> Validation
validateContentsChar c =
  declare "The character is a printable or space" $ Char.isPrint c || Char.isSpace c

newtype PropertyName = PropertyName
  { unPropertyName :: Text
  }
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (IsString, ToJSONKey)
  deriving (FromJSON, ToJSON) via (Autodocodec PropertyName)
  deriving (ToYaml) via (AutodocodecYaml PropertyName)

instance Validity PropertyName where
  validate x@(PropertyName t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validatePropertyNameChar
      ]

instance NFData PropertyName

instance FromJSONKey PropertyName where
  fromJSONKey = JSON.FromJSONKeyTextParser parseJSONPropertyName

instance HasCodec PropertyName where
  codec =
    named "PropertyName" $
      bimapCodec (left renderValidationChains . parsePropertyName) unPropertyName codec

parseJSONPropertyName :: (MonadFail m) => Text -> m PropertyName
parseJSONPropertyName t =
  case propertyName t of
    Nothing -> fail $ concat ["Invalid property name: ", T.unpack t]
    Just h -> pure h

emptyPropertyName :: PropertyName
emptyPropertyName = PropertyName ""

propertyName :: Text -> Maybe PropertyName
propertyName = constructValid . PropertyName

parsePropertyName :: Text -> Either [ValidationChain] PropertyName
parsePropertyName = checkValidity . PropertyName

validPropertyNameChar :: Char -> Bool
validPropertyNameChar = validationIsValid . validatePropertyNameChar

validatePropertyNameChar :: Char -> Validation
validatePropertyNameChar = validateTagChar

newtype PropertyValue = PropertyValue
  { unPropertyValue :: Text
  }
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (IsString, FromJSONKey, ToJSONKey)
  deriving (FromJSON, ToJSON) via (Autodocodec PropertyValue)
  deriving (ToYaml) via (AutodocodecYaml PropertyValue)

instance Validity PropertyValue where
  validate x@(PropertyValue t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) $ \c ->
          declare "The character is a valid property value character" $ validPropertyValueChar c
      ]

instance NFData PropertyValue

instance HasCodec PropertyValue where
  codec =
    named "PropertyValue" $
      bimapCodec (left renderValidationChains . parsePropertyValue) unPropertyValue codec

emptyPropertyValue :: PropertyValue
emptyPropertyValue = PropertyValue ""

propertyValue :: Text -> Maybe PropertyValue
propertyValue = constructValid . PropertyValue

parsePropertyValue :: Text -> Either [ValidationChain] PropertyValue
parsePropertyValue = checkValidity . PropertyValue

validPropertyValueChar :: Char -> Bool
validPropertyValueChar = validHeaderChar

newtype TimestampName = TimestampName
  { unTimestampName :: Text
  }
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (IsString, ToJSONKey)
  deriving (FromJSON, ToJSON) via (Autodocodec TimestampName)
  deriving (ToYaml) via (AutodocodecYaml TimestampName)

instance Validity TimestampName where
  validate x@(TimestampName t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validateTimestampNameChar
      ]

instance NFData TimestampName

instance FromJSONKey TimestampName where
  fromJSONKey = JSON.FromJSONKeyTextParser parseJSONTimestampName

instance HasCodec TimestampName where
  codec =
    named "TimestampName" $
      bimapCodec (left renderValidationChains . parseTimestampName) unTimestampName codec
        <??> [ "Name of a Timestamp",
               "You can any timestamp name you like, but by convention they are all upper-case.",
               "Some standard timestamp names provide semantics for timestamps:",
               "AFTER: This entry will only become relevant after the given timestamp.",
               "BEGIN: This entry describes an event that begins on the given timestamp (inclusive).",
               "END: This entry describes an event that ends on the given timestamp (exclusive).",
               "DEADLINE: This entry describes a task that needs to be done before the given timestamp (exclusive).",
               "SCHEDULED: This entry describes an occurrence that happens at a given timestamp."
             ]

parseJSONTimestampName :: (MonadFail m) => Text -> m TimestampName
parseJSONTimestampName t =
  case timestampName t of
    Nothing -> fail $ concat ["Invalid timestamp name: ", T.unpack t]
    Just h -> pure h

emptyTimestampName :: TimestampName
emptyTimestampName = TimestampName ""

timestampName :: Text -> Maybe TimestampName
timestampName = constructValid . TimestampName

parseTimestampName :: Text -> Either [ValidationChain] TimestampName
parseTimestampName = checkValidity . TimestampName

validTimestampNameChar :: Char -> Bool
validTimestampNameChar = validationIsValid . validateTimestampNameChar

validateTimestampNameChar :: Char -> Validation
validateTimestampNameChar = validateHeaderChar

data Timestamp
  = TimestampDay !Day
  | TimestampLocalTime !LocalTime
  deriving (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Timestamp)
  deriving (ToYaml) via (AutodocodecYaml Timestamp)

instance Validity Timestamp where
  validate ts =
    mconcat
      [ genericValidate ts,
        case ts of
          TimestampDay _ -> valid
          TimestampLocalTime lt -> validateImpreciseLocalTime lt
      ]

instance NFData Timestamp

instance HasCodec Timestamp where
  codec =
    named "Timestamp" $
      dimapCodec f g $
        eitherCodec dayCodec localTimeCodec
    where
      f = \case
        Left d -> TimestampDay d
        Right lt -> TimestampLocalTime lt
      g = \case
        TimestampDay d -> Left d
        TimestampLocalTime lt -> Right lt

timestampString :: Timestamp -> String
timestampString =
  \case
    TimestampDay d -> renderDayString d
    TimestampLocalTime lt -> renderLocalTimeString lt

timestampText :: Timestamp -> Text
timestampText = T.pack . timestampString

timestampPrettyString :: Timestamp -> String
timestampPrettyString =
  \case
    TimestampDay d -> renderDayString d
    TimestampLocalTime lt -> formatTime defaultTimeLocale "%F %T" lt

timestampPrettyText :: Timestamp -> Text
timestampPrettyText = T.pack . timestampPrettyString

parseTimestampString :: String -> Either TimeParseError Timestamp
parseTimestampString s =
  (TimestampDay <$> parseDayString s)
    `altEither` (TimestampLocalTime <$> parseLocalTimeString s)

parseTimestampText :: Text -> Either TimeParseError Timestamp
parseTimestampText = parseTimestampString . T.unpack

timestampDay :: Timestamp -> Day
timestampDay =
  \case
    TimestampDay d -> d
    TimestampLocalTime (LocalTime d _) -> d

timestampLocalTime :: Timestamp -> LocalTime
timestampLocalTime =
  \case
    TimestampDay d -> LocalTime d midnight
    TimestampLocalTime lt -> lt

newtype TodoState = TodoState
  { unTodoState :: Text
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)
  deriving (FromJSON, ToJSON) via (Autodocodec TodoState)
  deriving (ToYaml) via (AutodocodecYaml TodoState)

instance Validity TodoState where
  validate x@(TodoState t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validateTodoStateChar
      ]

instance NFData TodoState

instance HasCodec TodoState where
  codec =
    named "TodoState" $
      bimapCodec (left renderValidationChains . parseTodoState) unTodoState codec

todoState :: Text -> Maybe TodoState
todoState = constructValid . TodoState

parseTodoState :: Text -> Either [ValidationChain] TodoState
parseTodoState = checkValidity . TodoState

validTodoStateChar :: Char -> Bool
validTodoStateChar = validationIsValid . validateTodoStateChar

validateTodoStateChar :: Char -> Validation
validateTodoStateChar = validateHeaderChar

newtype StateHistory = StateHistory
  { unStateHistory :: [StateHistoryEntry]
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec StateHistory)
  deriving (ToYaml) via (AutodocodecYaml StateHistory)

instance Validity StateHistory where
  validate st@(StateHistory hs) =
    mconcat
      [ genericValidate st,
        declare "The entries are stored in reverse chronological order" $
          all
            (\(a, b) -> stateHistoryEntryTimestamp a >= stateHistoryEntryTimestamp b)
            (conseqs hs)
      ]

instance NFData StateHistory

instance HasCodec StateHistory where
  codec =
    named "StateHistory" $
      bimapCodec
        prettyValidate
        id
        (dimapCodec StateHistory unStateHistory codec)
        <?> "In reverse chronological order"

emptyStateHistory :: StateHistory
emptyStateHistory = StateHistory []

nullStateHistory :: StateHistory -> Bool
nullStateHistory = (== emptyStateHistory)

data StateHistoryEntry = StateHistoryEntry
  { stateHistoryEntryNewState :: !(Maybe TodoState),
    stateHistoryEntryTimestamp :: !UTCTime
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec StateHistoryEntry)
  deriving (ToYaml) via (AutodocodecYaml StateHistoryEntry)

instance Validity StateHistoryEntry where
  validate she@StateHistoryEntry {..} =
    mconcat
      [ genericValidate she,
        decorate "stateHistoryEntryTimestamp" $ validateImpreciseUTCTime stateHistoryEntryTimestamp
      ]

instance NFData StateHistoryEntry

compareStateHistoryEntryReverseChronologically :: StateHistoryEntry -> StateHistoryEntry -> Ordering
compareStateHistoryEntryReverseChronologically =
  mconcat
    [ comparing $ Down . stateHistoryEntryTimestamp,
      comparing stateHistoryEntryNewState
    ]

instance HasCodec StateHistoryEntry where
  codec =
    named "StateHistoryEntry" $
      parseAlternative
        ( object "StateHistoryEntry" $
            StateHistoryEntry
              <$> requiredField "state" "new state"
                .= stateHistoryEntryNewState
              <*> requiredFieldWith "time" utctimeCodec "time at which the state change happened"
                .= stateHistoryEntryTimestamp
        )
        ( object "StateHistoryEntry (legacy)" $
            StateHistoryEntry
              <$> requiredField "new-state" "new state"
                .= stateHistoryEntryNewState
              <*> requiredFieldWith "timestamp" utctimeCodec "time at which the state change happened"
                .= stateHistoryEntryTimestamp
        )

newtype Tag = Tag
  { unTag :: Text
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)
  deriving (FromJSON, ToJSON) via (Autodocodec Tag)
  deriving (ToYaml) via (AutodocodecYaml Tag)

instance Validity Tag where
  validate x@(Tag t) =
    mconcat
      [ genericValidate x,
        decorateList (T.unpack t) validateTagChar
      ]

instance NFData Tag

instance HasCodec Tag where
  codec =
    named "Tag" $
      bimapCodec (left renderValidationChains . parseTag) unTag codec

emptyTag :: Tag
emptyTag = Tag ""

tag :: Text -> Maybe Tag
tag = constructValid . Tag

parseTag :: Text -> Either [ValidationChain] Tag
parseTag = checkValidity . Tag

validTagChar :: Char -> Bool
validTagChar = validationIsValid . validateTagChar

validateTagChar :: Char -> Validation
validateTagChar c =
  mconcat
    [ validateHeaderChar c,
      declare "The character is not whitespace" $ not $ Char.isSpace c,
      declare "The character is not a parenthesis" $ c `notElem` ['(', ')']
    ]

data Logbook
  = LogbookOpen !UTCTime ![LogbookEntry]
  | LogbookClosed ![LogbookEntry]
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Logbook)
  deriving (ToYaml) via (AutodocodecYaml Logbook)

instance Validity Logbook where
  validate lb =
    mconcat
      [ genericValidate lb,
        let lbes = case lb of
              LogbookOpen _ es -> es
              LogbookClosed es -> es
         in decorate "The consecutive logbook entries happen after each other" $
              decorateList (conseqs lbes) $
                \(lbe1, lbe2) ->
                  declare "The former happens after the latter" $
                    logbookEntryStart lbe1 >= logbookEntryEnd lbe2,
        case lb of
          LogbookOpen u lbes ->
            mconcat
              [ decorate "The open time" $ validateImpreciseUTCTime u,
                declare "The open time occurred after the last entry ended" $
                  case lbes of
                    [] -> True
                    (lbe : _) -> u >= logbookEntryEnd lbe
              ]
          LogbookClosed _ -> valid
      ]

conseqs :: [a] -> [(a, a)]
conseqs = \case
  [] -> []
  [_] -> []
  (a : b : as) -> (a, b) : conseqs (b : as)

instance NFData Logbook

instance HasCodec Logbook where
  codec =
    named "Logbook" $
      bimapCodec prettyValidate id $
        bimapCodec f g (listCodec tupCodec)
          <??> [ "Logbook entries, in reverse chronological order.",
                 "Only the first element of this list has an optional 'end'."
               ]
    where
      tupCodec :: JSONCodec (UTCTime, Maybe UTCTime)
      tupCodec =
        object "LogbookEntry" $
          (,)
            <$> requiredFieldWith
              "start"
              utctimeCodec
              "start of the logbook entry"
              .= fst
            <*> optionalFieldWith
              "end"
              utctimeCodec
              "end of the logbook entry"
              .= snd
      f es = case NE.nonEmpty es of
        Nothing -> Right $ LogbookClosed []
        Just ((start, mEnd) :| rest) -> do
          let firstFunc = case mEnd of
                Nothing -> LogbookOpen start
                Just end ->
                  LogbookClosed
                    . ( ( LogbookEntry
                            { logbookEntryStart = start,
                              logbookEntryEnd = end
                            }
                        )
                          :
                      )
          es_ <- forM rest $ \(start_, mEnd_) -> case mEnd_ of
            Nothing -> Left "Missing 'end' in logbook."
            Just end ->
              Right $
                LogbookEntry
                  { logbookEntryStart = start_,
                    logbookEntryEnd = end
                  }
          pure $ firstFunc es_
      g = \case
        LogbookOpen start es -> (start, Nothing) : map (\LogbookEntry {..} -> (logbookEntryStart, Just logbookEntryEnd)) es
        LogbookClosed es -> map (\LogbookEntry {..} -> (logbookEntryStart, Just logbookEntryEnd)) es

emptyLogbook :: Logbook
emptyLogbook = LogbookClosed []

nullLogbook :: Logbook -> Bool
nullLogbook = (== emptyLogbook)

logbookOpen :: Logbook -> Bool
logbookOpen =
  \case
    LogbookOpen _ _ -> True
    LogbookClosed {} -> False

logbookClosed :: Logbook -> Bool
logbookClosed =
  \case
    LogbookClosed _ -> True
    LogbookOpen {} -> False

data LogbookEntry = LogbookEntry
  { logbookEntryStart :: !UTCTime,
    logbookEntryEnd :: !UTCTime
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec LogbookEntry)
  deriving (ToYaml) via (AutodocodecYaml LogbookEntry)

instance Validity LogbookEntry where
  validate lbe@LogbookEntry {..} =
    mconcat
      [ genericValidate lbe,
        declare "The start time occurred before the end time" $ logbookEntryStart <= logbookEntryEnd,
        decorate "logbookEntryStart" $ validateImpreciseUTCTime logbookEntryStart,
        decorate "logbookEntryEnd" $ validateImpreciseUTCTime logbookEntryEnd
      ]

instance NFData LogbookEntry

instance HasCodec LogbookEntry where
  codec =
    named "LogbookEntry" $
      bimapCodec prettyValidate id $
        object "LogbookEntry" $
          LogbookEntry
            <$> requiredFieldWith "start" utctimeCodec "start of the logbook entry"
              .= logbookEntryStart
            <*> requiredFieldWith "end" utctimeCodec "end of the logbook entry"
              .= logbookEntryEnd

logbookEntryDiffTime :: LogbookEntry -> NominalDiffTime
logbookEntryDiffTime LogbookEntry {..} = diffUTCTime logbookEntryEnd logbookEntryStart

getLocalTime :: IO LocalTime
getLocalTime = (\zt -> utcToLocalTime (zonedTimeZone zt) (zonedTimeToUTC zt)) <$> getZonedTime

dayCodec :: JSONCodec Day
dayCodec =
  named "Day" $
    bimapCodec (left renderTimeParseError . parseDayString) renderDayString codec
      <?> T.pack dayFormat

dayFormat :: String
dayFormat = "%F"

parseDayString :: String -> Either TimeParseError Day
parseDayString = parseTimeEither defaultTimeLocale dayFormat

renderDayString :: Day -> String
renderDayString = formatTime defaultTimeLocale dayFormat

utctimeCodec :: JSONCodec UTCTime
utctimeCodec =
  named "UTCTime" $
    bimapCodec (left renderTimeParseError . parseUTCTimeString) renderUTCTimeString codec
      <?> T.pack utctimeFormat

utctimeFormat :: String
utctimeFormat = "%F %T%Q"

parseUTCTimeString :: String -> Either TimeParseError UTCTime
parseUTCTimeString s = fmap mkImpreciseUTCTime $
  case parseTimeEither defaultTimeLocale utctimeFormat s of
    Right u -> Right u
    Left err ->
      case parseTimeEither defaultTimeLocale "%FT%T%QZ" s `altEither` parseTimeEither defaultTimeLocale "%F %T%Q%z" s of
        Right u -> Right u
        Left _ -> Left err

renderUTCTimeString :: UTCTime -> String
renderUTCTimeString = formatTime defaultTimeLocale utctimeFormat

localTimeCodec :: JSONCodec LocalTime
localTimeCodec =
  named "LocalTime" $
    bimapCodec (left renderTimeParseError . parseLocalTimeString) renderLocalTimeString codec
      <?> T.pack localTimeFormat

localTimeFormat :: String
localTimeFormat = "%F %T%Q"

parseLocalTimeString :: String -> Either TimeParseError LocalTime
parseLocalTimeString s = fmap mkImpreciseLocalTime $
  case parseTimeEither defaultTimeLocale localTimeFormat s of
    Right u -> Right u
    Left err -> case parseTimeEither defaultTimeLocale "%FT%T%QZ" s of
      Right u -> Right u
      Left _ -> Left err

renderLocalTimeString :: LocalTime -> String
renderLocalTimeString = formatTime defaultTimeLocale localTimeFormat

-- | A time that does not match the format it was parsed with.
data TimeParseError = TimeParseError
  { timeParseErrorInput :: !String,
    timeParseErrorFormat :: !String
  }
  deriving (Show, Eq)

renderTimeParseError :: TimeParseError -> String
renderTimeParseError TimeParseError {..} =
  concat ["Failed to parse time value: ", timeParseErrorInput, " via ", timeParseErrorFormat]

parseTimeEither :: (ParseTime a) => TimeLocale -> String -> String -> Either TimeParseError a
parseTimeEither locale format string = case parseTimeM True locale format string of
  Nothing ->
    Left
      TimeParseError
        { timeParseErrorInput = string,
          timeParseErrorFormat = format
        }
  Just r -> Right r

instance HasCodec (Path Rel File) where
  codec = bimapCodec (left (show @SomeException) . parseRelFile) fromRelFile codec <?> "relative filepath"

deriving via (AutodocodecYaml (Path Rel File)) instance ToYaml (Path Rel File)

mkImpreciseUTCTime :: UTCTime -> UTCTime
mkImpreciseUTCTime u = u {utctDayTime = secondsToDiffTime (floor (utctDayTime u))}

validateImpreciseUTCTime :: UTCTime -> Validation
validateImpreciseUTCTime = validateImpreciseLocalTime . utcToLocalTime utc

mkImpreciseLocalTime :: LocalTime -> LocalTime
mkImpreciseLocalTime lt = lt {localTimeOfDay = mkImpreciseTimeOfDay (localTimeOfDay lt)}

validateImpreciseLocalTime :: LocalTime -> Validation
validateImpreciseLocalTime lt =
  let tod = localTimeOfDay lt
   in validateImpreciseTimeOfDay tod

mkImpreciseTimeOfDay :: TimeOfDay -> TimeOfDay
mkImpreciseTimeOfDay tod = tod {todSec = integerToPico (floor (todSec tod))}

validateImpreciseTimeOfDay :: TimeOfDay -> Validation
validateImpreciseTimeOfDay tod =
  declare "The number of seconds is integer" $
    let sec = todSec tod
     in ceiling sec == (floor sec :: Int)

instance Validity TZ where
  validate = trivialValidation

instance Validity TZLabel

instance HasCodec TZLabel where
  codec =
    named "TZLabel" $
      bimapCodec (left renderTZLabelParseError . parseTZLabel) renderTZLabel codec
        <??> docs
    where
      docs = "All possible timezone labels:" : map renderTZLabel [minBound :: TZLabel .. maxBound]

-- | What a value that failed validation says about why, for a person to read.
renderValidationChains :: [ValidationChain] -> String
renderValidationChains = fromMaybe "" . prettyValidation . Validation

newtype TZLabelParseError = TZLabelParseErrorUnknown Text
  deriving (Show, Eq)

renderTZLabelParseError :: TZLabelParseError -> String
renderTZLabelParseError = \case
  TZLabelParseErrorUnknown t -> concat ["Unknown TZ Label: ", show @Text t]

parseTZLabel :: Text -> Either TZLabelParseError TZLabel
parseTZLabel t = case fromTZName (TE.encodeUtf8 t) of
  Nothing -> Left $ TZLabelParseErrorUnknown t
  Just l -> Right l

renderTZLabel :: TZLabel -> Text
renderTZLabel = TE.decodeLatin1 . toTZName

altEither :: Either a b -> Either a b -> Either a b
altEither (Right b) _ = Right b
altEither (Left _) e = e

-- | Loses nothing, because a Pico counts picoseconds in an Integer.
integerToPico :: Integer -> Pico
integerToPico = fromInteger

-- | Loses nothing, because a NominalDiffTime counts picoseconds in an Integer.
integerToNominalDiffTime :: Integer -> NominalDiffTime
integerToNominalDiffTime = fromInteger
