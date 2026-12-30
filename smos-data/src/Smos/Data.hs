{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Data
  ( module Smos.Data.Types,
    versionCheck,
    dataVersionCheck,
    VersionCheck (..),
    versionsErrorHelp,
    readWriteDataVersionsHelpMessage,
    writeDataVersionsHelpMessage,
    readDataVersionsHelpMessage,
    readSmosFile,
    writeSmosFile,
    writeNewSmosFile,
    NewFileResult (..),
    SmosFileParseError (..),
    renderSmosFileParseError,
    parseSmosFile,
    parseSmosFileYaml,
    parseSmosFileJSON,
    SmosDataParseError (..),
    renderSmosDataParseError,
    parseSmosData,
    parseSmosDataYaml,
    parseSmosDataJSON,
    smosFileBS,
    smosFileYamlBS,
    smosFileJSONBS,
    smosFileJSONPrettyBS,
    emptySmosFile,
    makeSmosFile,
    smosFileClockOutEverywhere,
    entryClockIn,
    entryClockOut,
    logbookClockIn,
    mkLogOpen,
    logbookClockOut,
    mkLogbookEntry,
    todoStateIsDone,
    mTodoStateIsDone,
    entryIsDone,
    stateHistoryState,
    stateHistorySetState,
    mkStateHistoryEntry,
    entryState,
    entrySetState,
    entrySetProperty,
  )
where

import Control.Arrow
import Control.DeepSeq
import Data.Aeson as JSON
import Data.Aeson.Encode.Pretty as JSON
import Data.ByteString (ByteString)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map as M
import Data.SemVer as Version
import Data.Time
import Data.Tree
import Data.Validity
import Data.Yaml as Yaml
import Data.Yaml.Builder as Yaml
import GHC.Generics (Generic)
import Lens.Micro
import Path
import Path.IO
import Smos.Data.NewFile
import Smos.Data.Types
import UnliftIO.IO.File

readSmosFile :: Path Abs File -> IO (Maybe (Either SmosFileParseError SmosFile))
readSmosFile fp = do
  mContents <- forgivingAbsence $ SB.readFile $ toFilePath fp
  case mContents of
    Nothing -> pure Nothing
    Just "" -> pure $ Just $ Right emptySmosFile
    Just contents_ -> pure $ Just $ parseSmosFile contents_

writeSmosFile :: Path Abs File -> SmosFile -> IO ()
writeSmosFile fp sf = do
  ensureDir $ parent fp
  writeBinaryFileDurableAtomic (toFilePath fp) (smosFileBS sf)

-- | Write a smos file, but only if there is nothing at its path yet.
writeNewSmosFile :: Path Abs File -> SmosFile -> IO NewFileResult
writeNewSmosFile fp sf = writeNewFileWith (\path -> writeSmosFile path sf) fp

parseSmosFile :: ByteString -> Either SmosFileParseError SmosFile
parseSmosFile = parseWithVersionCheck parseSmosData

parseSmosFileYaml :: ByteString -> Either SmosFileParseError SmosFile
parseSmosFileYaml = parseWithVersionCheck parseSmosDataYaml

parseSmosFileJSON :: ByteString -> Either SmosFileParseError SmosFile
parseSmosFileJSON = parseWithVersionCheck parseSmosDataJSON

data VersionCheck
  = -- | Should fail to parse
    VersionCheckOlderThanSupportedMajor
  | -- | May succeed in parsing
    VersionCheckOlderThanSupportedMinor
  | -- | Should succeed in parsing
    VersionCheckSupported
  | -- | May succeed in parsing
    VersionCheckNewerThanSupportedMinor
  | -- | Should fail to parse
    VersionCheckNewerThanSupportedMajor
  deriving (Show, Eq, Generic)

instance NFData VersionCheck

versionCheck :: Version -> Version -> Version -> VersionCheck
versionCheck oldestSupported newestSupported versionToCheck =
  let parsedMajor = versionToCheck ^. Version.major
      oldestMajor = oldestSupported ^. Version.major
      newestMajor = newestSupported ^. Version.major
      parsedMinor = versionToCheck ^. Version.minor
      oldestMinor = oldestSupported ^. Version.minor
      newestMinor = newestSupported ^. Version.minor
      checkUpper = case compare parsedMajor newestMajor of
        LT -> VersionCheckSupported
        EQ -> case compare parsedMinor newestMinor of
          GT -> VersionCheckNewerThanSupportedMinor
          _ -> VersionCheckSupported
        GT -> VersionCheckNewerThanSupportedMajor
   in case compare oldestMajor parsedMajor of
        LT -> checkUpper
        EQ -> case compare parsedMinor oldestMinor of
          LT -> VersionCheckOlderThanSupportedMinor
          _ -> checkUpper
        GT -> VersionCheckOlderThanSupportedMajor

dataVersionCheck :: Version -> VersionCheck
dataVersionCheck = versionCheck oldestParsableDataVersion newestParsableDataVersion

parseWithVersionCheck ::
  (forall a. (FromJSON a) => ByteString -> Either SmosDataParseError a) ->
  ByteString ->
  Either SmosFileParseError SmosFile
parseWithVersionCheck parseFunc sb =
  case parseFunc sb of
    Right sf -> Right sf
    Left _ -> do
      case parseFunc sb of
        Left err -> Left $ SmosFileParseErrorData err
        Right Versioned {..} ->
          case dataVersionCheck versionedVersion of
            VersionCheckOlderThanSupportedMajor -> Left $ SmosFileParseErrorOlderThanSupportedMajor versionedVersion
            VersionCheckNewerThanSupportedMajor -> Left $ SmosFileParseErrorNewerThanSupportedMajor versionedVersion
            -- MAYBE Allow showing warnings when a minor version is too old or new
            VersionCheckOlderThanSupportedMinor {} -> case parseEither parseJSON versionedValue of
              Left err -> Left $ SmosFileParseErrorValue err
              Right sf -> Right sf
            VersionCheckSupported {} -> case parseEither parseJSON versionedValue of
              Left err -> Left $ SmosFileParseErrorValue err
              Right sf -> Right sf
            VersionCheckNewerThanSupportedMinor {} -> case parseEither parseJSON versionedValue of
              Left err -> Left $ SmosFileParseErrorValue err
              Right sf -> Right sf

data SmosFileParseError
  = SmosFileParseErrorData !SmosDataParseError
  | -- | The version the file was written with
    SmosFileParseErrorOlderThanSupportedMajor !Version
  | -- | The version the file was written with
    SmosFileParseErrorNewerThanSupportedMajor !Version
  | -- | What aeson says about the versioned value, which it only says as text.
    SmosFileParseErrorValue !String
  deriving (Show)

renderSmosFileParseError :: SmosFileParseError -> String
renderSmosFileParseError = \case
  SmosFileParseErrorData err -> renderSmosDataParseError err
  SmosFileParseErrorOlderThanSupportedMajor v ->
    unlines $
      [ unwords
          [ "This file was generated by an older version of smos, downgrade to support at most major version",
            show @Int $ v ^. Version.major,
            "of the smos data format to parse it."
          ],
        ""
      ]
        ++ versionsErrorHelp oldestParsableDataVersion v newestParsableDataVersion
  SmosFileParseErrorNewerThanSupportedMajor v ->
    unlines $
      [ unwords
          [ "This file was generated by a newer version of smos, upgrade to support at least major version",
            show @Int (v ^. Version.major),
            "of the smos data format to parse it."
          ],
        ""
      ]
        ++ versionsErrorHelp oldestParsableDataVersion v newestParsableDataVersion
  SmosFileParseErrorValue err -> err

versionsErrorHelp :: Version -> Version -> Version -> [String]
versionsErrorHelp oldestSupported current newestSupported =
  [ unwords ["Oldest supported: ", Version.toString oldestSupported],
    unwords ["Newest supported: ", Version.toString newestSupported],
    "",
    unwords ["Checked:          ", Version.toString current]
  ]

readWriteDataVersionsHelpMessage :: [String]
readWriteDataVersionsHelpMessage =
  concat
    [ writeDataVersionsHelpMessage,
      [""],
      readDataVersionsHelpMessage
    ]

writeDataVersionsHelpMessage :: [String]
writeDataVersionsHelpMessage =
  [ unwords ["Current Smos data format version:", Version.toString currentDataVersion]
  ]

readDataVersionsHelpMessage :: [String]
readDataVersionsHelpMessage =
  [ unwords ["Oldest parseable Smos data format version:", Version.toString oldestParsableDataVersion],
    unwords ["Newest parseable Smos data format version:", Version.toString newestParsableDataVersion]
  ]

data SmosDataParseError
  = SmosDataParseErrorYaml !Yaml.ParseException
  | -- | What aeson says, which it only says as text.
    SmosDataParseErrorJSON !String
  | SmosDataParseErrorNeitherJSONNorYaml
      !String
      !Yaml.ParseException
  deriving (Show)

renderSmosDataParseError :: SmosDataParseError -> String
renderSmosDataParseError = \case
  SmosDataParseErrorYaml pye -> Yaml.prettyPrintParseException pye
  SmosDataParseErrorJSON pje -> pje
  SmosDataParseErrorNeitherJSONNorYaml pje pye ->
    unlines ["Failed to parse smos data as json:", pje, "and also as yaml:", Yaml.prettyPrintParseException pye]

parseSmosData :: (FromJSON a) => ByteString -> Either SmosDataParseError a
parseSmosData bs =
  case Yaml.decodeEither' bs of
    Right pyv -> pure pyv
    Left pye -> case JSON.eitherDecode (LB.fromStrict bs) of
      Right pjv -> pure pjv
      Left pje -> Left $ SmosDataParseErrorNeitherJSONNorYaml pje pye

parseSmosDataYaml :: (FromJSON a) => ByteString -> Either SmosDataParseError a
parseSmosDataYaml = left SmosDataParseErrorYaml . Yaml.decodeEither'

parseSmosDataJSON :: (FromJSON a) => ByteString -> Either SmosDataParseError a
parseSmosDataJSON = left SmosDataParseErrorJSON . JSON.eitherDecode . LB.fromStrict

smosFileBS :: SmosFile -> ByteString
smosFileBS = smosFileYamlBS

smosFileYamlBS :: SmosFile -> ByteString
smosFileYamlBS = Yaml.toByteString . Versioned currentDataVersion

smosFileJSONBS :: SmosFile -> LB.ByteString
smosFileJSONBS = JSON.encode . Versioned currentDataVersion

smosFileJSONPrettyBS :: SmosFile -> LB.ByteString
smosFileJSONPrettyBS = JSON.encodePretty . Versioned currentDataVersion

emptySmosFile :: SmosFile
emptySmosFile = makeSmosFile []

makeSmosFile :: Forest Entry -> SmosFile
makeSmosFile f = SmosFile {unSmosFile = f}

smosFileClockOutEverywhere :: UTCTime -> SmosFile -> SmosFile
smosFileClockOutEverywhere now sf = sf {unSmosFile = goF (unSmosFile sf)}
  where
    goT (Node e f_) = Node (entryClockOut now e) (goF f_)
    goF = map goT

entryClockIn :: UTCTime -> Entry -> Entry
entryClockIn now e = maybe e (\lb -> e {entryLogbook = lb}) $ logbookClockIn now (entryLogbook e)

entryClockOut :: UTCTime -> Entry -> Entry
entryClockOut now e = maybe e (\lb -> e {entryLogbook = lb}) $ logbookClockOut now (entryLogbook e)

todoStateIsDone :: TodoState -> Bool
todoStateIsDone = \case
  "CANCELLED" -> True
  "DONE" -> True
  "FAILED" -> True
  _ -> False

-- | 'False' if 'Nothing'.
mTodoStateIsDone :: Maybe TodoState -> Bool
mTodoStateIsDone = maybe False todoStateIsDone

entryIsDone :: Entry -> Bool
entryIsDone = mTodoStateIsDone . entryState

logbookClockIn :: UTCTime -> Logbook -> Maybe Logbook
logbookClockIn now =
  \case
    LogbookClosed es ->
      let d = mkLogOpen now es
       in case es of
            [] -> d
            (LogbookEntry {..} : rest) ->
              if logbookEntryEnd == now
                then mkLogOpen logbookEntryStart rest
                else d
    LogbookOpen {} -> Nothing

logbookClockOut :: UTCTime -> Logbook -> Maybe Logbook
logbookClockOut now =
  \case
    LogbookClosed {} -> Nothing
    LogbookOpen start es -> do
      e <- mkLogbookEntry start now
      constructValid $ LogbookClosed $ e : es

mkLogOpen :: UTCTime -> [LogbookEntry] -> Maybe Logbook
mkLogOpen now es = constructValid $ LogbookOpen (mkImpreciseUTCTime now) es

mkLogbookEntry :: UTCTime -> UTCTime -> Maybe LogbookEntry
mkLogbookEntry start now = constructValid $ LogbookEntry (mkImpreciseUTCTime start) (mkImpreciseUTCTime now)

stateHistoryState :: StateHistory -> Maybe TodoState
stateHistoryState (StateHistory tups) =
  case tups of
    [] -> Nothing
    (StateHistoryEntry mts _ : _) -> mts

stateHistorySetState :: UTCTime -> Maybe TodoState -> StateHistory -> Maybe StateHistory
stateHistorySetState now mts sh = do
  let e = mkStateHistoryEntry now mts
  constructValid $ sh {unStateHistory = e : unStateHistory sh}

mkStateHistoryEntry :: UTCTime -> Maybe TodoState -> StateHistoryEntry
mkStateHistoryEntry now mts = StateHistoryEntry mts (mkImpreciseUTCTime now)

entryState :: Entry -> Maybe TodoState
entryState = stateHistoryState . entryStateHistory

entrySetState :: UTCTime -> Maybe TodoState -> Entry -> Maybe Entry
entrySetState now mts e = do
  sh' <- stateHistorySetState now mts $ entryStateHistory e
  pure $ e {entryStateHistory = sh'}

entrySetProperty :: PropertyName -> PropertyValue -> Entry -> Entry
entrySetProperty name value entry =
  entry {entryProperties = M.insert name value (entryProperties entry)}
