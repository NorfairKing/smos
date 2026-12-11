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
import GHC.Generics (Generic)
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

instance Semigroup KeyMap where
  (<>) km1 km2 =
    KeyMap
      { keyMapFileKeyMap = keyMapFileKeyMap km1 <> keyMapFileKeyMap km2,
        keyMapBrowserKeyMap = keyMapBrowserKeyMap km1 <> keyMapBrowserKeyMap km2,
        keyMapReportsKeyMap = keyMapReportsKeyMap km1 <> keyMapReportsKeyMap km2,
        keyMapHelpKeyMap = keyMapHelpKeyMap km1 <> keyMapHelpKeyMap km2,
        keyMapAnyKeyMap = keyMapAnyKeyMap km1 <> keyMapAnyKeyMap km2
      }

instance Monoid KeyMap where
  mempty =
    KeyMap
      { keyMapFileKeyMap = mempty,
        keyMapBrowserKeyMap = mempty,
        keyMapReportsKeyMap = mempty,
        keyMapHelpKeyMap = mempty,
        keyMapAnyKeyMap = mempty
      }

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

instance Semigroup FileKeyMap where
  (<>) km1 km2 =
    FileKeyMap
      { fileKeyMapEmptyMatchers = fileKeyMapEmptyMatchers km1 <> fileKeyMapEmptyMatchers km2,
        fileKeyMapEntryMatchers = fileKeyMapEntryMatchers km1 <> fileKeyMapEntryMatchers km2,
        fileKeyMapHeaderMatchers = fileKeyMapHeaderMatchers km1 <> fileKeyMapHeaderMatchers km2,
        fileKeyMapContentsMatchers =
          fileKeyMapContentsMatchers km1 <> fileKeyMapContentsMatchers km2,
        fileKeyMapTimestampsMatchers =
          fileKeyMapTimestampsMatchers km1 <> fileKeyMapTimestampsMatchers km2,
        fileKeyMapPropertiesMatchers =
          fileKeyMapPropertiesMatchers km1 <> fileKeyMapPropertiesMatchers km2,
        fileKeyMapStateHistoryMatchers =
          fileKeyMapStateHistoryMatchers km1 <> fileKeyMapStateHistoryMatchers km2,
        fileKeyMapTagsMatchers = fileKeyMapTagsMatchers km1 <> fileKeyMapTagsMatchers km2,
        fileKeyMapLogbookMatchers = fileKeyMapLogbookMatchers km1 <> fileKeyMapLogbookMatchers km2,
        fileKeyMapAnyMatchers = fileKeyMapAnyMatchers km1 <> fileKeyMapAnyMatchers km2
      }

instance Monoid FileKeyMap where
  mempty =
    FileKeyMap
      { fileKeyMapEmptyMatchers = mempty,
        fileKeyMapEntryMatchers = mempty,
        fileKeyMapHeaderMatchers = mempty,
        fileKeyMapContentsMatchers = mempty,
        fileKeyMapTimestampsMatchers = mempty,
        fileKeyMapPropertiesMatchers = mempty,
        fileKeyMapStateHistoryMatchers = mempty,
        fileKeyMapTagsMatchers = mempty,
        fileKeyMapLogbookMatchers = mempty,
        fileKeyMapAnyMatchers = mempty
      }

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

instance Semigroup BrowserKeyMap where
  bkm1 <> bkm2 =
    let BrowserKeyMap _ _ _ _ _ = undefined
     in BrowserKeyMap
          { browserKeyMapExistentMatchers = browserKeyMapExistentMatchers bkm1 <> browserKeyMapExistentMatchers bkm2,
            browserKeyMapInProgressMatchers = browserKeyMapInProgressMatchers bkm1 <> browserKeyMapInProgressMatchers bkm2,
            browserKeyMapEmptyMatchers = browserKeyMapEmptyMatchers bkm1 <> browserKeyMapEmptyMatchers bkm2,
            browserKeyMapFilterMatchers = browserKeyMapEmptyMatchers bkm1 <> browserKeyMapEmptyMatchers bkm2,
            browserKeyMapAnyMatchers = browserKeyMapAnyMatchers bkm1 <> browserKeyMapAnyMatchers bkm2
          }

instance Monoid BrowserKeyMap where
  mempty =
    let BrowserKeyMap _ _ _ _ _ = undefined
     in BrowserKeyMap
          { browserKeyMapExistentMatchers = mempty,
            browserKeyMapInProgressMatchers = mempty,
            browserKeyMapEmptyMatchers = mempty,
            browserKeyMapFilterMatchers = mempty,
            browserKeyMapAnyMatchers = mempty
          }

data ReportsKeyMap = ReportsKeyMap
  { reportsKeymapNextActionReportKeyMap :: !NextActionReportKeyMap,
    reportsKeymapWaitingReportKeyMap :: !WaitingReportKeyMap,
    reportsKeymapOngoingReportKeyMap :: !OngoingReportKeyMap,
    reportsKeymapTimestampsReportKeyMap :: !TimestampsReportKeyMap,
    reportsKeymapStuckReportKeyMap :: !StuckReportKeyMap,
    reportsKeymapWorkReportKeyMap :: !WorkReportKeyMap,
    reportsKeymapAnyMatchers :: !KeyMappings
  }

instance Semigroup ReportsKeyMap where
  rkm1 <> rkm2 =
    let ReportsKeyMap _ _ _ _ _ _ _ = undefined
     in ReportsKeyMap
          { reportsKeymapNextActionReportKeyMap =
              reportsKeymapNextActionReportKeyMap rkm1 <> reportsKeymapNextActionReportKeyMap rkm2,
            reportsKeymapWaitingReportKeyMap =
              reportsKeymapWaitingReportKeyMap rkm1 <> reportsKeymapWaitingReportKeyMap rkm2,
            reportsKeymapOngoingReportKeyMap =
              reportsKeymapOngoingReportKeyMap rkm1 <> reportsKeymapOngoingReportKeyMap rkm2,
            reportsKeymapTimestampsReportKeyMap =
              reportsKeymapTimestampsReportKeyMap rkm1 <> reportsKeymapTimestampsReportKeyMap rkm2,
            reportsKeymapStuckReportKeyMap =
              reportsKeymapStuckReportKeyMap rkm1 <> reportsKeymapStuckReportKeyMap rkm2,
            reportsKeymapWorkReportKeyMap =
              reportsKeymapWorkReportKeyMap rkm1 <> reportsKeymapWorkReportKeyMap rkm2,
            reportsKeymapAnyMatchers =
              reportsKeymapAnyMatchers rkm1 <> reportsKeymapAnyMatchers rkm2
          }

instance Monoid ReportsKeyMap where
  mempty =
    ReportsKeyMap
      { reportsKeymapNextActionReportKeyMap = mempty,
        reportsKeymapWaitingReportKeyMap = mempty,
        reportsKeymapOngoingReportKeyMap = mempty,
        reportsKeymapTimestampsReportKeyMap = mempty,
        reportsKeymapStuckReportKeyMap = mempty,
        reportsKeymapWorkReportKeyMap = mempty,
        reportsKeymapAnyMatchers = mempty
      }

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

instance Semigroup NextActionReportKeyMap where
  narkm1 <> narkm2 =
    let NextActionReportKeyMap _ _ _ = undefined
     in NextActionReportKeyMap
          { nextActionReportKeyMapMatchers = nextActionReportKeyMapMatchers narkm1 <> nextActionReportKeyMapMatchers narkm2,
            nextActionReportKeyMapSearchMatchers = nextActionReportKeyMapSearchMatchers narkm1 <> nextActionReportKeyMapSearchMatchers narkm2,
            nextActionReportKeyMapAnyMatchers = nextActionReportKeyMapAnyMatchers narkm1 <> nextActionReportKeyMapAnyMatchers narkm2
          }

instance Monoid NextActionReportKeyMap where
  mappend = (<>)
  mempty =
    NextActionReportKeyMap
      { nextActionReportKeyMapMatchers = mempty,
        nextActionReportKeyMapSearchMatchers = mempty,
        nextActionReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup WaitingReportKeyMap where
  narkm1 <> narkm2 =
    let WaitingReportKeyMap _ _ _ = undefined
     in WaitingReportKeyMap
          { waitingReportKeyMapMatchers = waitingReportKeyMapMatchers narkm1 <> waitingReportKeyMapMatchers narkm2,
            waitingReportKeyMapSearchMatchers = waitingReportKeyMapSearchMatchers narkm1 <> waitingReportKeyMapSearchMatchers narkm2,
            waitingReportKeyMapAnyMatchers = waitingReportKeyMapAnyMatchers narkm1 <> waitingReportKeyMapAnyMatchers narkm2
          }

instance Monoid WaitingReportKeyMap where
  mappend = (<>)
  mempty =
    WaitingReportKeyMap
      { waitingReportKeyMapMatchers = mempty,
        waitingReportKeyMapSearchMatchers = mempty,
        waitingReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup OngoingReportKeyMap where
  narkm1 <> narkm2 =
    let OngoingReportKeyMap _ _ _ = undefined
     in OngoingReportKeyMap
          { ongoingReportKeyMapMatchers = ongoingReportKeyMapMatchers narkm1 <> ongoingReportKeyMapMatchers narkm2,
            ongoingReportKeyMapSearchMatchers = ongoingReportKeyMapSearchMatchers narkm1 <> ongoingReportKeyMapSearchMatchers narkm2,
            ongoingReportKeyMapAnyMatchers = ongoingReportKeyMapAnyMatchers narkm1 <> ongoingReportKeyMapAnyMatchers narkm2
          }

instance Monoid OngoingReportKeyMap where
  mappend = (<>)
  mempty =
    OngoingReportKeyMap
      { ongoingReportKeyMapMatchers = mempty,
        ongoingReportKeyMapSearchMatchers = mempty,
        ongoingReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup TimestampsReportKeyMap where
  narkm1 <> narkm2 =
    let TimestampsReportKeyMap _ _ _ = undefined
     in TimestampsReportKeyMap
          { timestampsReportKeyMapMatchers = timestampsReportKeyMapMatchers narkm1 <> timestampsReportKeyMapMatchers narkm2,
            timestampsReportKeyMapSearchMatchers = timestampsReportKeyMapSearchMatchers narkm1 <> timestampsReportKeyMapSearchMatchers narkm2,
            timestampsReportKeyMapAnyMatchers = timestampsReportKeyMapAnyMatchers narkm1 <> timestampsReportKeyMapAnyMatchers narkm2
          }

instance Monoid TimestampsReportKeyMap where
  mappend = (<>)
  mempty =
    TimestampsReportKeyMap
      { timestampsReportKeyMapMatchers = mempty,
        timestampsReportKeyMapSearchMatchers = mempty,
        timestampsReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup StuckReportKeyMap where
  narkm1 <> narkm2 =
    let StuckReportKeyMap _ _ = undefined
     in StuckReportKeyMap
          { stuckReportKeyMapMatchers = stuckReportKeyMapMatchers narkm1 <> stuckReportKeyMapMatchers narkm2,
            stuckReportKeyMapAnyMatchers = stuckReportKeyMapAnyMatchers narkm1 <> stuckReportKeyMapAnyMatchers narkm2
          }

instance Monoid StuckReportKeyMap where
  mappend = (<>)
  mempty =
    StuckReportKeyMap
      { stuckReportKeyMapMatchers = mempty,
        stuckReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup WorkReportKeyMap where
  narkm1 <> narkm2 =
    let WorkReportKeyMap _ _ _ = undefined
     in WorkReportKeyMap
          { workReportKeyMapMatchers = workReportKeyMapMatchers narkm1 <> workReportKeyMapMatchers narkm2,
            workReportKeyMapSearchMatchers = workReportKeyMapSearchMatchers narkm1 <> workReportKeyMapSearchMatchers narkm2,
            workReportKeyMapAnyMatchers = workReportKeyMapAnyMatchers narkm1 <> workReportKeyMapAnyMatchers narkm2
          }

instance Monoid WorkReportKeyMap where
  mappend = (<>)
  mempty =
    WorkReportKeyMap
      { workReportKeyMapMatchers = mempty,
        workReportKeyMapSearchMatchers = mempty,
        workReportKeyMapAnyMatchers = mempty
      }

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

instance Semigroup HelpKeyMap where
  hkm1 <> hkm2 =
    let HelpKeyMap _ _ _ = undefined
     in HelpKeyMap
          { helpKeyMapHelpMatchers = helpKeyMapHelpMatchers hkm1 <> helpKeyMapHelpMatchers hkm2,
            helpKeyMapSearchMatchers = helpKeyMapSearchMatchers hkm1 <> helpKeyMapSearchMatchers hkm2,
            helpKeyMapAnyMatchers = helpKeyMapAnyMatchers hkm1 <> helpKeyMapAnyMatchers hkm2
          }

instance Monoid HelpKeyMap where
  mempty =
    let HelpKeyMap _ _ _ = undefined
     in HelpKeyMap
          { helpKeyMapHelpMatchers = mempty,
            helpKeyMapSearchMatchers = mempty,
            helpKeyMapAnyMatchers = mempty
          }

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
