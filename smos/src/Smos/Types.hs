{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Types
  ( module Smos.Types,
    module Smos.Monad,
  )
where

import Autodocodec
import Brick.Main as B (halt)
import Brick.Types (BrickEvent (..), EventM)
import Control.Concurrent.Async
import Control.Monad.Reader hiding (reader)
import Control.Monad.State
import qualified Control.Monad.Trans.Resource as Resource (InternalState)
import Control.Monad.Writer
import Cursor.FileOrDir
import Cursor.Simple.List.NonEmpty
import Cursor.Text
import Cursor.Types
import qualified Data.Char as Char
import Data.Function
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Sequence (Seq)
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Time.Zones
import Data.Validity
import GHC.Generics (Generic, Generically (..))
import Lens.Micro
import OptEnvConf
import Path
import Path.IO
import Smos.Cursor.Entry
import Smos.Cursor.FileBrowser
import Smos.Cursor.Report.Entry
import Smos.Cursor.Report.Next
import Smos.Cursor.Report.Ongoing
import Smos.Cursor.Report.Stuck
import Smos.Cursor.Report.Timestamps
import Smos.Cursor.Report.Waiting
import Smos.Cursor.Report.Work
import Smos.Cursor.SmosFile
import Smos.Cursor.SmosFileEditor
import Smos.Data (SmosFileParseError)
import Smos.Keys
import Smos.Monad hiding (reader)
import Smos.Report.OptParse
import UnliftIO.Resource

data SmosConfig = SmosConfig
  { smosConfigKeyMap :: !KeyMap,
    smosConfigReportSettings :: !ReportSettings,
    smosConfigExplainerMode :: !Bool,
    smosConfigSandboxMode :: !Bool,
    smosConfigEditor :: !(Maybe String)
  }

data KeyMap = KeyMap
  { keyMapFileKeyMap :: !FileKeyMap,
    keyMapBrowserKeyMap :: !BrowserKeyMap,
    keyMapReportsKeyMap :: !ReportsKeyMap,
    keyMapHelpKeyMap :: !HelpKeyMap,
    keyMapAnyKeyMap :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically KeyMap)

keyMapActions :: KeyMap -> [AnyAction]
keyMapActions (KeyMap keyMapFileKeyMap keyMapBrowserKeyMap keyMapReportsKeyMap keyMapHelpKeyMap keyMapAnyKeyMap) =
  concat
    [ fileKeyMapActions keyMapFileKeyMap,
      browserKeyMapActions keyMapBrowserKeyMap,
      reportsKeyMapActions keyMapReportsKeyMap,
      helpKeyMapActions keyMapHelpKeyMap,
      keyMappingsActions keyMapAnyKeyMap
    ]

data FileKeyMap = FileKeyMap
  { fileKeyMapEmptyMatchers :: !KeyMappings,
    fileKeyMapEntryMatchers :: !KeyMappings,
    fileKeyMapHeaderMatchers :: !KeyMappings,
    fileKeyMapContentsMatchers :: !KeyMappings,
    fileKeyMapTimestampsMatchers :: !KeyMappings,
    fileKeyMapPropertiesMatchers :: !KeyMappings,
    fileKeyMapStateHistoryMatchers :: !KeyMappings,
    fileKeyMapTagsMatchers :: !KeyMappings,
    fileKeyMapLogbookMatchers :: !KeyMappings,
    fileKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically FileKeyMap)

fileKeyMapActions :: FileKeyMap -> [AnyAction]
fileKeyMapActions
  ( FileKeyMap
      fileKeyMapEmptyMatchers
      fileKeyMapEntryMatchers
      fileKeyMapHeaderMatchers
      fileKeyMapContentsMatchers
      fileKeyMapTimestampsMatchers
      fileKeyMapPropertiesMatchers
      fileKeyMapStateHistoryMatchers
      fileKeyMapTagsMatchers
      fileKeyMapLogbookMatchers
      fileKeyMapAnyMatchers
    ) =
    concatMap
      keyMappingsActions
      [ fileKeyMapEmptyMatchers,
        fileKeyMapEntryMatchers,
        fileKeyMapHeaderMatchers,
        fileKeyMapContentsMatchers,
        fileKeyMapTimestampsMatchers,
        fileKeyMapPropertiesMatchers,
        fileKeyMapStateHistoryMatchers,
        fileKeyMapTagsMatchers,
        fileKeyMapLogbookMatchers,
        fileKeyMapAnyMatchers
      ]

data BrowserKeyMap = BrowserKeyMap
  { browserKeyMapExistentMatchers :: !KeyMappings,
    browserKeyMapInProgressMatchers :: !KeyMappings,
    browserKeyMapEmptyMatchers :: !KeyMappings,
    browserKeyMapFilterMatchers :: !KeyMappings,
    browserKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically BrowserKeyMap)

browserKeyMapActions :: BrowserKeyMap -> [AnyAction]
browserKeyMapActions BrowserKeyMap {..} =
  let BrowserKeyMap _ _ _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ browserKeyMapExistentMatchers,
          browserKeyMapInProgressMatchers,
          browserKeyMapEmptyMatchers,
          browserKeyMapFilterMatchers,
          browserKeyMapAnyMatchers
        ]

data ReportsKeyMap = ReportsKeyMap
  { reportsKeymapNextActionReportKeyMap :: !NextActionReportKeyMap,
    reportsKeymapWaitingReportKeyMap :: !WaitingReportKeyMap,
    reportsKeymapOngoingReportKeyMap :: !OngoingReportKeyMap,
    reportsKeymapTimestampsReportKeyMap :: !TimestampsReportKeyMap,
    reportsKeymapStuckReportKeyMap :: !StuckReportKeyMap,
    reportsKeymapWorkReportKeyMap :: !WorkReportKeyMap,
    reportsKeymapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically ReportsKeyMap)

reportsKeyMapActions :: ReportsKeyMap -> [AnyAction]
reportsKeyMapActions ReportsKeyMap {..} =
  let ReportsKeyMap _ _ _ _ _ _ _ = undefined
   in concat
        [ nextActionReportKeyMapActions reportsKeymapNextActionReportKeyMap,
          waitingReportKeyMapActions reportsKeymapWaitingReportKeyMap,
          ongoingReportKeyMapActions reportsKeymapOngoingReportKeyMap,
          timestampsReportKeyMapActions reportsKeymapTimestampsReportKeyMap,
          stuckReportKeyMapActions reportsKeymapStuckReportKeyMap,
          workReportKeyMapActions reportsKeymapWorkReportKeyMap,
          keyMappingsActions reportsKeymapAnyMatchers
        ]

data NextActionReportKeyMap = NextActionReportKeyMap
  { nextActionReportKeyMapMatchers :: !KeyMappings,
    nextActionReportKeyMapSearchMatchers :: !KeyMappings,
    nextActionReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically NextActionReportKeyMap)

nextActionReportKeyMapActions :: NextActionReportKeyMap -> [AnyAction]
nextActionReportKeyMapActions NextActionReportKeyMap {..} =
  let NextActionReportKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ nextActionReportKeyMapMatchers,
          nextActionReportKeyMapSearchMatchers,
          nextActionReportKeyMapAnyMatchers
        ]

data WaitingReportKeyMap = WaitingReportKeyMap
  { waitingReportKeyMapMatchers :: !KeyMappings,
    waitingReportKeyMapSearchMatchers :: !KeyMappings,
    waitingReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically WaitingReportKeyMap)

waitingReportKeyMapActions :: WaitingReportKeyMap -> [AnyAction]
waitingReportKeyMapActions WaitingReportKeyMap {..} =
  let WaitingReportKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ waitingReportKeyMapMatchers,
          waitingReportKeyMapSearchMatchers,
          waitingReportKeyMapAnyMatchers
        ]

data OngoingReportKeyMap = OngoingReportKeyMap
  { ongoingReportKeyMapMatchers :: !KeyMappings,
    ongoingReportKeyMapSearchMatchers :: !KeyMappings,
    ongoingReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically OngoingReportKeyMap)

ongoingReportKeyMapActions :: OngoingReportKeyMap -> [AnyAction]
ongoingReportKeyMapActions OngoingReportKeyMap {..} =
  let OngoingReportKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ ongoingReportKeyMapMatchers,
          ongoingReportKeyMapSearchMatchers,
          ongoingReportKeyMapAnyMatchers
        ]

data TimestampsReportKeyMap = TimestampsReportKeyMap
  { timestampsReportKeyMapMatchers :: !KeyMappings,
    timestampsReportKeyMapSearchMatchers :: !KeyMappings,
    timestampsReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically TimestampsReportKeyMap)

timestampsReportKeyMapActions :: TimestampsReportKeyMap -> [AnyAction]
timestampsReportKeyMapActions TimestampsReportKeyMap {..} =
  let TimestampsReportKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ timestampsReportKeyMapMatchers,
          timestampsReportKeyMapSearchMatchers,
          timestampsReportKeyMapAnyMatchers
        ]

data StuckReportKeyMap = StuckReportKeyMap
  { stuckReportKeyMapMatchers :: !KeyMappings,
    stuckReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically StuckReportKeyMap)

stuckReportKeyMapActions :: StuckReportKeyMap -> [AnyAction]
stuckReportKeyMapActions StuckReportKeyMap {..} =
  let StuckReportKeyMap _ _ = undefined
   in concatMap
        keyMappingsActions
        [ stuckReportKeyMapMatchers,
          stuckReportKeyMapAnyMatchers
        ]

data WorkReportKeyMap = WorkReportKeyMap
  { workReportKeyMapMatchers :: !KeyMappings,
    workReportKeyMapSearchMatchers :: !KeyMappings,
    workReportKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically WorkReportKeyMap)

workReportKeyMapActions :: WorkReportKeyMap -> [AnyAction]
workReportKeyMapActions WorkReportKeyMap {..} =
  let WorkReportKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ workReportKeyMapMatchers,
          workReportKeyMapSearchMatchers,
          workReportKeyMapAnyMatchers
        ]

keyMapHelpMatchers :: KeyMap -> KeyMappings
keyMapHelpMatchers km =
  let HelpKeyMap {..} = keyMapHelpKeyMap km
   in helpKeyMapHelpMatchers <> helpKeyMapSearchMatchers

data HelpKeyMap = HelpKeyMap
  { helpKeyMapHelpMatchers :: !KeyMappings,
    helpKeyMapSearchMatchers :: !KeyMappings,
    helpKeyMapAnyMatchers :: !KeyMappings
  }
  deriving stock (Generic)
  deriving (Semigroup, Monoid) via (Generically HelpKeyMap)

helpKeyMapActions :: HelpKeyMap -> [AnyAction]
helpKeyMapActions HelpKeyMap {..} =
  let HelpKeyMap _ _ _ = undefined
   in concatMap
        keyMappingsActions
        [ helpKeyMapHelpMatchers,
          helpKeyMapSearchMatchers,
          helpKeyMapAnyMatchers
        ]

type KeyMappings = [KeyMapping]

keyMappingsActions :: KeyMappings -> [AnyAction]
keyMappingsActions = map keyMappingAction

data KeyMapping
  = KeyMappingVtyExactly !KeyPress !Action
  | KeyMappingAnyTypeableChar !(ActionUsing Char)
  | KeyMappingCatchAll !Action
  | KeyMappingCombination !KeyPress !KeyMapping

keyMappingAction :: KeyMapping -> AnyAction
keyMappingAction = \case
  KeyMappingVtyExactly _ a -> AnyActionPlain a
  KeyMappingAnyTypeableChar au -> AnyActionUsingChar au
  KeyMappingCatchAll a -> AnyActionPlain a
  KeyMappingCombination _ km -> keyMappingAction km

newtype ActionName = ActionName
  { unActionName :: Text
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString, Semigroup, Monoid)

instance Validity ActionName

instance HasCodec ActionName where
  codec = dimapCodec ActionName unActionName codec

data Action = Action
  { actionName :: !ActionName,
    actionFunc :: !(SmosM ()),
    actionDescription :: !Text
  }

data ActionUsing a = ActionUsing
  { actionUsingName :: !ActionName,
    actionUsingFunc :: !(a -> SmosM ()),
    actionUsingDescription :: !Text
  }

data AnyAction
  = AnyActionPlain !Action
  | AnyActionUsingChar !(ActionUsing Char)

anyActionName :: AnyAction -> ActionName
anyActionName = \case
  (AnyActionPlain a) -> actionName a
  (AnyActionUsingChar au) -> actionUsingName au

anyActionDescription :: AnyAction -> Text
anyActionDescription = \case
  (AnyActionPlain a) -> actionDescription a
  (AnyActionUsingChar au) -> actionUsingDescription au

type Event = BrickEvent ResourceName SmosEvent

data SmosEvent
  = SmosEventUpdateTime
  | SmosEventSaveFile

type SmosM = MkSmosM ResourceName SmosConfig SmosState

runSmosM ::
  Resource.InternalState ->
  SmosConfig ->
  SmosM a ->
  EventM ResourceName SmosState (a, [Text])
runSmosM = runMkSmosM

data SmosState = SmosState
  { smosStateNow :: !UTCTime,
    smosStateTimeZone :: !TZ,
    smosStateCursor :: !EditorCursor,
    smosStateKeyHistory :: !(Seq KeyPress),
    smosStateAsyncs :: ![Async ()],
    smosStateDebugInfo :: !DebugInfo,
    smosStateErrorMessages :: ![Text] -- In reverse order
  }

addErrorMessage :: Text -> SmosM ()
addErrorMessage t = tell [t]

runSmosAsync :: IO () -> SmosM ()
runSmosAsync func = do
  (_, a) <- allocate (async func) wait
  modify (\ss -> ss {smosStateAsyncs = a : smosStateAsyncs ss})

data DebugInfo = DebugInfo
  { debugInfoLastMatches :: !(Maybe (NonEmpty ActivationDebug))
  }

data ActivationDebug = ActivationDebug
  { activationDebugPrecedence :: !Precedence,
    activationDebugPriority :: !Priority,
    activationDebugMatch :: !(Seq KeyPress),
    activationDebugName :: !ActionName
  }

data Priority
  = PriorityCatchAll
  | PriorityMatchAnyChar
  | PriorityMatchExact -- Has higher priority.
  deriving (Eq, Ord)

data Precedence
  = PrecedenceAnyMatcher
  | PrecedenceSpecificMatcher -- Has higher priority.
  deriving (Eq, Ord)

data ResourceName
  = ResourceNameTextCursor
  | ResourceNameViewport
  deriving (Show, Eq, Ord)

quit :: Action
quit =
  Action
    { actionName = "quit",
      actionDescription = "Quit Smos",
      actionFunc = liftEventM B.halt
    }

-- [ Help Cursor ] --
-- I cannot factor this out because of the following circular dependency:
--
-- HelpCursor -> KeyMapping
--    ^             |
--    |             v
-- SmosState <- SmosM
--
-- and EditorCursor depends on HelpCursor, so that has the same problem
data HelpCursor = HelpCursor
  { helpCursorTitle :: !Text,
    helpCursorSearchBar :: !TextCursor,
    helpCursorSelectedKeyHelpCursors :: !(Maybe (NonEmptyCursor KeyHelpCursor)),
    helpCursorKeyHelpCursors :: ![KeyHelpCursor],
    helpCursorSelection :: !HelpCursorSelection
  }
  deriving (Show, Generic)

instance Validity HelpCursor

data HelpCursorSelection
  = HelpCursorSelectionSelected
  | HelpCursorSelectionSearchSelected
  deriving (Show, Generic)

instance Validity HelpCursorSelection

makeHelpCursor :: Text -> KeyMappings -> HelpCursor
makeHelpCursor title kms =
  HelpCursor
    { helpCursorTitle = title,
      helpCursorSearchBar = emptyTextCursor,
      helpCursorSelectedKeyHelpCursors = hcs,
      helpCursorKeyHelpCursors = khcs,
      helpCursorSelection = HelpCursorSelectionSelected
    }
  where
    hcs = makeNonEmptyCursor <$> NE.nonEmpty khcs
    khcs = makeKeyHelpCursors kms

makeKeyHelpCursors :: KeyMappings -> [KeyHelpCursor]
makeKeyHelpCursors = sortKeyHelpCursors . combine . map makeKeyHelpCursor
  where
    sortKeyHelpCursors = sortOn $ \khc -> case keyHelpCursorKeyBinding khc of
      [] -> Nothing
      kbs -> Just $ minimum $ map keyCombinationComplexity kbs
    combine =
      map (combineKeyHelpCursors . NE.fromList) -- Safe because of 'groupBy'
        . groupBy ((==) `on` keyHelpCursorName)
        . sortBy (compare `on` keyHelpCursorName)

makeKeyHelpCursor :: KeyMapping -> KeyHelpCursor
makeKeyHelpCursor =
  \case
    KeyMappingVtyExactly kp a ->
      KeyHelpCursor
        { keyHelpCursorKeyBinding = [KeyCombinationPressExactly kp],
          keyHelpCursorName = actionName a,
          keyHelpCursorDescription = actionDescription a
        }
    KeyMappingAnyTypeableChar au ->
      KeyHelpCursor
        { keyHelpCursorKeyBinding = [KeyCombinationPressAnyChar],
          keyHelpCursorName = actionUsingName au,
          keyHelpCursorDescription = actionUsingDescription au
        }
    KeyMappingCatchAll a ->
      KeyHelpCursor
        { keyHelpCursorKeyBinding = [KeyCombinationPressAny],
          keyHelpCursorName = actionName a,
          keyHelpCursorDescription = actionDescription a
        }
    KeyMappingCombination kp km_ ->
      let khc = makeKeyHelpCursor km_
       in khc
            { keyHelpCursorKeyBinding = map (KeyCombinationPress kp) (keyHelpCursorKeyBinding khc)
            }

helpCursorKeySearchBarL :: Lens' HelpCursor TextCursor
helpCursorKeySearchBarL =
  lens helpCursorSearchBar $ \hc tc ->
    let query = rebuildTextCursor tc
        selected = searchHelpCursor query $ helpCursorKeyHelpCursors hc
     in hc
          { helpCursorSearchBar = tc,
            helpCursorSelectedKeyHelpCursors = makeNonEmptyCursor <$> NE.nonEmpty selected
          }

searchHelpCursor :: Text -> [KeyHelpCursor] -> [KeyHelpCursor]
searchHelpCursor query =
  filter ((T.toCaseFold query `T.isInfixOf`) . T.toCaseFold . unActionName . keyHelpCursorName)

helpCursorSelectedKeyHelpCursorsL :: Lens' HelpCursor (Maybe (NonEmptyCursor KeyHelpCursor))
helpCursorSelectedKeyHelpCursorsL =
  lens helpCursorSelectedKeyHelpCursors $ \hc ne -> hc {helpCursorSelectedKeyHelpCursors = ne}

helpCursorUp :: HelpCursor -> Maybe HelpCursor
helpCursorUp =
  helpCursorSelectedKeyHelpCursorsL $ \msc ->
    Just
      <$> case msc of
        Nothing -> Nothing
        Just sc -> nonEmptyCursorSelectPrev sc

helpCursorDown :: HelpCursor -> Maybe HelpCursor
helpCursorDown =
  helpCursorSelectedKeyHelpCursorsL $ \msc ->
    Just
      <$> case msc of
        Nothing -> Nothing
        Just sc -> nonEmptyCursorSelectNext sc

helpCursorStart :: HelpCursor -> HelpCursor
helpCursorStart = helpCursorSelectedKeyHelpCursorsL %~ fmap nonEmptyCursorSelectFirst

helpCursorEnd :: HelpCursor -> HelpCursor
helpCursorEnd = helpCursorSelectedKeyHelpCursorsL %~ fmap nonEmptyCursorSelectLast

helpCursorSelectionL :: Lens' HelpCursor HelpCursorSelection
helpCursorSelectionL = lens helpCursorSelection $ \hc hcs -> hc {helpCursorSelection = hcs}

helpCursorSelectHelp :: HelpCursor -> Maybe HelpCursor
helpCursorSelectHelp =
  helpCursorSelectionL $ \case
    HelpCursorSelectionSearchSelected -> Just HelpCursorSelectionSelected
    HelpCursorSelectionSelected -> Nothing

helpCursorSelectSearch :: HelpCursor -> Maybe HelpCursor
helpCursorSelectSearch =
  helpCursorSelectionL $ \case
    HelpCursorSelectionSelected -> Just HelpCursorSelectionSearchSelected
    HelpCursorSelectionSearchSelected -> Nothing

helpCursorToggleSelection :: HelpCursor -> HelpCursor
helpCursorToggleSelection =
  helpCursorSelectionL
    %~ ( \case
           HelpCursorSelectionSelected -> HelpCursorSelectionSearchSelected
           HelpCursorSelectionSearchSelected -> HelpCursorSelectionSelected
       )

helpCursorInsert :: Char -> HelpCursor -> Maybe HelpCursor
helpCursorInsert c = helpCursorKeySearchBarL $ textCursorInsert c

helpCursorAppend :: Char -> HelpCursor -> Maybe HelpCursor
helpCursorAppend c = helpCursorKeySearchBarL $ textCursorAppend c

helpCursorRemove :: HelpCursor -> Maybe HelpCursor
helpCursorRemove =
  helpCursorKeySearchBarL $ \tc ->
    case textCursorRemove tc of
      Nothing -> Nothing
      Just Deleted -> Nothing
      Just (Updated hc) -> Just hc

helpCursorDelete :: HelpCursor -> Maybe HelpCursor
helpCursorDelete =
  helpCursorKeySearchBarL $ \tc ->
    case textCursorDelete tc of
      Nothing -> Nothing
      Just Deleted -> Nothing
      Just (Updated hc) -> Just hc

data KeyHelpCursor = KeyHelpCursor
  { keyHelpCursorKeyBinding :: ![KeyCombination],
    keyHelpCursorName :: !ActionName,
    keyHelpCursorDescription :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity KeyHelpCursor

combineKeyHelpCursors :: NonEmpty KeyHelpCursor -> KeyHelpCursor
combineKeyHelpCursors (khc :| rest) =
  khc
    { keyHelpCursorKeyBinding =
        concat (keyHelpCursorKeyBinding khc : map keyHelpCursorKeyBinding rest)
    }

data KeyCombination
  = KeyCombinationPressExactly !KeyPress
  | KeyCombinationPressAnyChar
  | KeyCombinationPressAny
  | KeyCombinationPress !KeyPress !KeyCombination
  deriving (Show, Eq, Generic)

instance Validity KeyCombination

renderKeyCombination :: KeyCombination -> Text
renderKeyCombination = go
  where
    go :: KeyCombination -> Text
    go = \case
      (KeyCombinationPressExactly kp) -> renderKeyPress kp
      KeyCombinationPressAnyChar -> "<any char>"
      KeyCombinationPressAny -> "<any key>"
      (KeyCombinationPress kp km) -> renderKeyPress kp <> go km

-- Some measure of the complexity of a key combination.
-- This is only for ordering them in the help cursor
keyCombinationComplexity :: KeyCombination -> Word
keyCombinationComplexity = \case
  KeyCombinationPressExactly kp -> keyPressComplexity kp
  KeyCombinationPressAnyChar -> 2
  KeyCombinationPressAny -> 2
  KeyCombinationPress kp kc -> 1 + keyPressComplexity kp + keyCombinationComplexity kc

keyPressComplexity :: KeyPress -> Word
keyPressComplexity (KeyPress key mods) = (+ genericLength mods) $ case key of
  KChar c -> if Char.isAlpha c then 1 else 2
  _ -> 3

-- [ Editor Cursor ] --
--
-- Cannot factor this out because of the problem with help cursor.
data EditorCursor = EditorCursor
  { editorCursorLastOpenedFile :: !(Maybe (Path Abs File)),
    editorCursorFileCursor :: !(Maybe SmosFileEditorCursor),
    editorCursorBrowserCursor :: !(Maybe FileBrowserCursor),
    editorCursorReportCursor :: !(Maybe ReportCursor),
    editorCursorHelpCursor :: !(Maybe HelpCursor),
    editorCursorSelection :: !EditorSelection
  }

data StartingPath
  = StartingPathFile !(Path Abs File)
  | StartingPathDir !(Path Abs Dir)
  deriving (Show, Eq)

instance HasParser StartingPath where
  settingsParser =
    mapIO
      ( \fp -> do
          dir <- getCurrentDir
          resolveStartingPath dir fp
      )
      $ setting
        [ help "the file to edit",
          argument,
          reader str,
          metavar "FILE_OR_DIR",
          completer filePath
        ]

-- [allow:HsNoFilePath] This is where the argument enters the program, and whether it names a file or a directory is only known by looking.
resolveStartingPath :: Path Abs Dir -> FilePath -> IO StartingPath
resolveStartingPath curDir fp = do
  dir <- resolveDir curDir fp
  -- [allow:HsFileExistenceToctou] Whether the argument names a directory is what this function finds out.
  dirExists <- doesDirExist dir
  if dirExists
    then pure $ StartingPathDir dir
    else do
      p <- resolveFile curDir fp
      StartingPathFile <$> case fileExtension p of
        Nothing -> replaceExtension ".smos" p
        Just _ -> pure p

startEditorCursor :: (MonadResource m) => StartingPath -> m (Maybe (Either SmosFileParseError EditorCursor))
startEditorCursor = \case
  StartingPathFile fp -> do
    mErrOrCursor <- startSmosFileEditorCursor fp
    let go sfec =
          EditorCursor
            { editorCursorLastOpenedFile = Just fp,
              editorCursorFileCursor = Just sfec,
              editorCursorBrowserCursor = Nothing,
              editorCursorReportCursor = Nothing,
              editorCursorHelpCursor = Nothing,
              editorCursorSelection = EditorSelectionFileSelected
            }
    pure $ fmap (fmap go) mErrOrCursor
  StartingPathDir dp -> do
    fbc <- startFileBrowserCursor dp
    pure $
      Just $
        Right $
          EditorCursor
            { editorCursorLastOpenedFile = Nothing,
              editorCursorFileCursor = Nothing,
              editorCursorBrowserCursor = Just fbc,
              editorCursorReportCursor = Nothing,
              editorCursorHelpCursor = Nothing,
              editorCursorSelection = EditorSelectionBrowserSelected
            }

editorCursorFileCursorL :: Lens' EditorCursor (Maybe SmosFileEditorCursor)
editorCursorFileCursorL =
  lens editorCursorFileCursor $ \ec msfc -> ec {editorCursorFileCursor = msfc}

editorCursorBrowserCursorL :: Lens' EditorCursor (Maybe FileBrowserCursor)
editorCursorBrowserCursorL =
  lens editorCursorBrowserCursor $ \ec msfc -> ec {editorCursorBrowserCursor = msfc}

editorCursorReportCursorL :: Lens' EditorCursor (Maybe ReportCursor)
editorCursorReportCursorL =
  lens editorCursorReportCursor $ \ec msfc -> ec {editorCursorReportCursor = msfc}

editorCursorHelpCursorL :: Lens' EditorCursor (Maybe HelpCursor)
editorCursorHelpCursorL =
  lens editorCursorHelpCursor $ \ec msfc -> ec {editorCursorHelpCursor = msfc}

editorCursorSelectionL :: Lens' EditorCursor EditorSelection
editorCursorSelectionL = lens editorCursorSelection $ \ec es -> ec {editorCursorSelection = es}

editorCursorSelect :: EditorSelection -> EditorCursor -> EditorCursor
editorCursorSelect s = editorCursorSelectionL .~ s

editorCursorSwitchToHelp :: KeyMap -> EditorCursor -> EditorCursor
editorCursorSwitchToHelp km@KeyMap {..} ec =
  let withHelpBindings n ms = Just $ makeHelpCursor n $ ms ++ keyMapHelpMatchers km ++ keyMapAnyKeyMap
   in ec
        { editorCursorHelpCursor = case editorCursorSelection ec of
            EditorSelectionFileSelected -> case editorCursorFileCursor ec of
              Nothing -> Nothing
              Just sfec ->
                let FileKeyMap {..} = keyMapFileKeyMap
                 in ( \(t, ms) ->
                        withHelpBindings t $ ms ++ fileKeyMapAnyMatchers
                    )
                      $ case smosFileEditorCursorPresent sfec of
                        Nothing -> ("Empty file", fileKeyMapEmptyMatchers)
                        Just sfc ->
                          case sfc ^. smosFileCursorEntrySelectionL of
                            EntryCursorSelectionWholeEntrySelected -> ("Entry", fileKeyMapEntryMatchers)
                            EntryCursorSelectionHeaderSelected -> ("Header", fileKeyMapHeaderMatchers)
                            EntryCursorSelectionContentsSelected -> ("Contents", fileKeyMapContentsMatchers)
                            EntryCursorSelectionTimestampsSelected -> ("Timestamps", fileKeyMapTimestampsMatchers)
                            EntryCursorSelectionPropertiesSelected -> ("Properties", fileKeyMapPropertiesMatchers)
                            EntryCursorSelectionStateHistorySelected -> ("State History", fileKeyMapStateHistoryMatchers)
                            EntryCursorSelectionTagsSelected -> ("Tags", fileKeyMapTagsMatchers)
                            EntryCursorSelectionLogbookSelected -> ("Logbook", fileKeyMapLogbookMatchers)
            EditorSelectionBrowserSelected -> case editorCursorBrowserCursor ec of
              Nothing -> Nothing
              Just fbc ->
                let BrowserKeyMap {..} = keyMapBrowserKeyMap
                    BrowserKeyMap _ _ _ _ _ = keyMapBrowserKeyMap
                 in ( \(t, ms) ->
                        withHelpBindings t $ ms ++ browserKeyMapAnyMatchers
                    )
                      $ case fileBrowserCursorSelection fbc of
                        FileBrowserCursorSelectionSelected -> case fileBrowserSelected fbc of
                          Nothing -> ("File Browser: Empty directory", browserKeyMapEmptyMatchers)
                          Just (_, _, InProgress _) -> ("File Browser: New file or directory in progress", browserKeyMapInProgressMatchers)
                          Just (_, _, Existent _) -> ("File Browser: Existent file or directory", browserKeyMapExistentMatchers)
                        FileBrowserCursorSelectionFilterSelected -> ("File Browser: Filter bar", browserKeyMapFilterMatchers)
            EditorSelectionReportSelected ->
              case editorCursorReportCursor ec of
                Nothing -> Nothing
                Just rc ->
                  let ReportsKeyMap {..} = keyMapReportsKeyMap
                   in (\(t, ms) -> withHelpBindings t $ ms ++ reportsKeymapAnyMatchers) $
                        case rc of
                          ReportCursorNextActions NextActionReportCursor {..} ->
                            let NextActionReportKeyMap {..} = reportsKeymapNextActionReportKeyMap
                                NextActionReportKeyMap _ _ _ = reportsKeymapNextActionReportKeyMap
                             in (\(t, ms) -> (t, ms ++ nextActionReportKeyMapAnyMatchers)) $
                                  case entryReportCursorSelection nextActionReportCursorEntryReportCursor of
                                    EntryReportCursorSelectionSelected -> ("Next Action Report", nextActionReportKeyMapMatchers)
                                    EntryReportCursorSelectionFilterSelected -> ("Next Action Report, Search", nextActionReportKeyMapSearchMatchers)
                          ReportCursorWaiting WaitingReportCursor {..} ->
                            let WaitingReportKeyMap {..} = reportsKeymapWaitingReportKeyMap
                                WaitingReportKeyMap _ _ _ = reportsKeymapWaitingReportKeyMap
                             in (\(t, ms) -> (t, ms ++ waitingReportKeyMapAnyMatchers)) $
                                  case entryReportCursorSelection unWaitingReportCursor of
                                    EntryReportCursorSelectionSelected -> ("Waiting Report", waitingReportKeyMapMatchers)
                                    EntryReportCursorSelectionFilterSelected -> ("Waiting Report, Search", waitingReportKeyMapSearchMatchers)
                          ReportCursorOngoing OngoingReportCursor {..} ->
                            let OngoingReportKeyMap {..} = reportsKeymapOngoingReportKeyMap
                                OngoingReportKeyMap _ _ _ = reportsKeymapOngoingReportKeyMap
                             in (\(t, ms) -> (t, ms ++ ongoingReportKeyMapAnyMatchers)) $
                                  case entryReportCursorSelection unOngoingReportCursor of
                                    EntryReportCursorSelectionSelected -> ("Ongoing Report", ongoingReportKeyMapMatchers)
                                    EntryReportCursorSelectionFilterSelected -> ("Ongoing Report, Search", ongoingReportKeyMapSearchMatchers)
                          ReportCursorTimestamps TimestampsReportCursor {..} ->
                            let TimestampsReportKeyMap {..} = reportsKeymapTimestampsReportKeyMap
                                TimestampsReportKeyMap _ _ _ = reportsKeymapTimestampsReportKeyMap
                             in (\(t, ms) -> (t, ms ++ timestampsReportKeyMapAnyMatchers)) $
                                  case entryReportCursorSelection unTimestampsReportCursor of
                                    EntryReportCursorSelectionSelected -> ("Timestamps Report", timestampsReportKeyMapMatchers)
                                    EntryReportCursorSelectionFilterSelected -> ("Timestamps Report, Search", timestampsReportKeyMapSearchMatchers)
                          ReportCursorStuck _ ->
                            let StuckReportKeyMap {..} = reportsKeymapStuckReportKeyMap
                                StuckReportKeyMap _ _ = reportsKeymapStuckReportKeyMap
                             in (\(t, ms) -> (t, ms ++ stuckReportKeyMapAnyMatchers)) ("Stuck report", stuckReportKeyMapMatchers)
                          ReportCursorWork WorkReportCursor {..} ->
                            let WorkReportKeyMap {..} = reportsKeymapWorkReportKeyMap
                                WorkReportKeyMap _ _ _ = reportsKeymapWorkReportKeyMap
                             in (\(t, ms) -> (t, ms ++ workReportKeyMapAnyMatchers)) $
                                  case entryReportCursorSelection workReportCursorResultEntries of
                                    EntryReportCursorSelectionSelected -> ("Work Report", workReportKeyMapMatchers)
                                    EntryReportCursorSelectionFilterSelected -> ("Work Report, Search", workReportKeyMapSearchMatchers)
            EditorSelectionHelpSelected -> Nothing, -- Should not happen
          editorCursorSelection = EditorSelectionHelpSelected
        }

editorCursorUpdateTime :: TZ -> UTCTime -> EditorCursor -> EditorCursor
editorCursorUpdateTime zone now ec = ec {editorCursorFileCursor = smosFileEditorCursorUpdateTime zone now <$> editorCursorFileCursor ec}

data EditorSelection
  = EditorSelectionFileSelected
  | EditorSelectionBrowserSelected
  | EditorSelectionReportSelected
  | EditorSelectionHelpSelected
  deriving (Eq)

data ReportCursor
  = ReportCursorNextActions !NextActionReportCursor
  | ReportCursorWaiting !WaitingReportCursor
  | ReportCursorOngoing !OngoingReportCursor
  | ReportCursorTimestamps !TimestampsReportCursor
  | ReportCursorStuck !StuckReportCursor
  | ReportCursorWork !WorkReportCursor
