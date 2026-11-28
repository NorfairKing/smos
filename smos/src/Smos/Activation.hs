{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Activation
  ( currentKeyMappings,
    findActivations,
    Activation (..),
  )
where

import Cursor.DirForest
import Data.Foldable
import Data.List
import Data.Maybe
import Data.Ord as Ord
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import qualified Graphics.Vty as Vty
import Lens.Micro
import Smos.Cursor.Entry
import Smos.Cursor.FileBrowser
import Smos.Cursor.Report.Entry
import Smos.Cursor.Report.Next
import Smos.Cursor.Report.Ongoing
import Smos.Cursor.Report.Timestamps
import Smos.Cursor.Report.Waiting
import Smos.Cursor.Report.Work
import Smos.Cursor.SmosFile
import Smos.Cursor.SmosFileEditor
import Smos.Keys
import Smos.Types

currentKeyMappings :: KeyMap -> EditorCursor -> [(Precedence, KeyMapping)]
currentKeyMappings KeyMap {..} EditorCursor {..} =
  let anys = map ((,) PrecedenceAnyMatcher) keyMapAnyKeyMap
   in -- Note that the ordering matters so we need to put the anys at the end.
      (++ anys) $ case editorCursorSelection of
        EditorSelectionHelpSelected ->
          let HelpKeyMap {..} = keyMapHelpKeyMap
              helpAnys = map ((,) PrecedenceAnyMatcher) helpKeyMapAnyMatchers
           in (++ helpAnys) $ case editorCursorHelpCursor of
                Nothing -> []
                Just HelpCursor {..} ->
                  map ((,) PrecedenceSpecificMatcher) $
                    case helpCursorSelection of
                      HelpCursorSelectionSelected -> helpKeyMapHelpMatchers
                      HelpCursorSelectionSearchSelected -> helpKeyMapSearchMatchers
        EditorSelectionFileSelected ->
          let FileKeyMap {..} = keyMapFileKeyMap
              fileAnys = map ((,) PrecedenceAnyMatcher) fileKeyMapAnyMatchers
           in (++ fileAnys) $
                case editorCursorFileCursor of
                  Nothing -> []
                  Just sfec ->
                    map ((,) PrecedenceSpecificMatcher) $ case smosFileEditorCursorPresent sfec of
                      Nothing -> fileKeyMapEmptyMatchers
                      Just sfc ->
                        case sfc ^. smosFileCursorEntrySelectionL of
                          EntryCursorSelectionWholeEntrySelected -> fileKeyMapEntryMatchers
                          EntryCursorSelectionHeaderSelected -> fileKeyMapHeaderMatchers
                          EntryCursorSelectionContentsSelected -> fileKeyMapContentsMatchers
                          EntryCursorSelectionTimestampsSelected -> fileKeyMapTimestampsMatchers
                          EntryCursorSelectionPropertiesSelected -> fileKeyMapPropertiesMatchers
                          EntryCursorSelectionStateHistorySelected -> fileKeyMapStateHistoryMatchers
                          EntryCursorSelectionTagsSelected -> fileKeyMapTagsMatchers
                          EntryCursorSelectionLogbookSelected -> fileKeyMapLogbookMatchers
        EditorSelectionReportSelected -> case editorCursorReportCursor of
          Nothing -> []
          Just rc ->
            let ReportsKeyMap {..} = keyMapReportsKeyMap
                reportsAnys = map ((,) PrecedenceAnyMatcher) reportsKeymapAnyMatchers
             in (++ reportsAnys) $ case rc of
                  ReportCursorNextActions NextActionReportCursor {..} ->
                    let NextActionReportKeyMap {..} = reportsKeymapNextActionReportKeyMap
                        NextActionReportKeyMap _ _ _ = reportsKeymapNextActionReportKeyMap
                        nextActionReportAnys = map ((,) PrecedenceAnyMatcher) nextActionReportKeyMapAnyMatchers
                     in (++ nextActionReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) $
                            case entryReportCursorSelection nextActionReportCursorEntryReportCursor of
                              EntryReportCursorSelectionSelected -> nextActionReportKeyMapMatchers
                              EntryReportCursorSelectionFilterSelected -> nextActionReportKeyMapSearchMatchers
                  ReportCursorWaiting WaitingReportCursor {..} ->
                    let WaitingReportKeyMap {..} = reportsKeymapWaitingReportKeyMap
                        WaitingReportKeyMap _ _ _ = reportsKeymapWaitingReportKeyMap
                        waitingReportAnys = map ((,) PrecedenceAnyMatcher) waitingReportKeyMapAnyMatchers
                     in (++ waitingReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) $
                            case entryReportCursorSelection unWaitingReportCursor of
                              EntryReportCursorSelectionSelected -> waitingReportKeyMapMatchers
                              EntryReportCursorSelectionFilterSelected -> waitingReportKeyMapSearchMatchers
                  ReportCursorOngoing OngoingReportCursor {..} ->
                    let OngoingReportKeyMap {..} = reportsKeymapOngoingReportKeyMap
                        OngoingReportKeyMap _ _ _ = reportsKeymapOngoingReportKeyMap
                        ongoingReportAnys = map ((,) PrecedenceAnyMatcher) ongoingReportKeyMapAnyMatchers
                     in (++ ongoingReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) $
                            case entryReportCursorSelection unOngoingReportCursor of
                              EntryReportCursorSelectionSelected -> ongoingReportKeyMapMatchers
                              EntryReportCursorSelectionFilterSelected -> ongoingReportKeyMapSearchMatchers
                  ReportCursorTimestamps TimestampsReportCursor {..} ->
                    let TimestampsReportKeyMap {..} = reportsKeymapTimestampsReportKeyMap
                        TimestampsReportKeyMap _ _ _ = reportsKeymapTimestampsReportKeyMap
                        timestampsReportAnys = map ((,) PrecedenceAnyMatcher) timestampsReportKeyMapAnyMatchers
                     in (++ timestampsReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) $
                            case entryReportCursorSelection unTimestampsReportCursor of
                              EntryReportCursorSelectionSelected -> timestampsReportKeyMapMatchers
                              EntryReportCursorSelectionFilterSelected -> timestampsReportKeyMapSearchMatchers
                  ReportCursorStuck _ ->
                    let StuckReportKeyMap {..} = reportsKeymapStuckReportKeyMap
                        StuckReportKeyMap _ _ = reportsKeymapStuckReportKeyMap
                        stuckReportAnys = map ((,) PrecedenceAnyMatcher) stuckReportKeyMapAnyMatchers
                     in (++ stuckReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) stuckReportKeyMapMatchers
                  ReportCursorWork WorkReportCursor {..} ->
                    let WorkReportKeyMap {..} = reportsKeymapWorkReportKeyMap
                        WorkReportKeyMap _ _ _ = reportsKeymapWorkReportKeyMap
                        workReportAnys = map ((,) PrecedenceAnyMatcher) workReportKeyMapAnyMatchers
                     in (++ workReportAnys) $
                          map ((,) PrecedenceSpecificMatcher) $
                            case entryReportCursorSelection workReportCursorResultEntries of
                              EntryReportCursorSelectionSelected -> workReportKeyMapMatchers
                              EntryReportCursorSelectionFilterSelected -> workReportKeyMapSearchMatchers
        EditorSelectionBrowserSelected ->
          case editorCursorBrowserCursor of
            Nothing -> []
            Just fbc ->
              let BrowserKeyMap {..} = keyMapBrowserKeyMap
                  BrowserKeyMap _ _ _ _ _ = keyMapBrowserKeyMap
                  browserAnys = map ((,) PrecedenceAnyMatcher) browserKeyMapAnyMatchers
               in (++ browserAnys) $
                    map ((,) PrecedenceSpecificMatcher) $
                      case fileBrowserCursorSelection fbc of
                        FileBrowserCursorSelectionSelected ->
                          case fileBrowserSelected fbc of
                            Nothing -> browserKeyMapEmptyMatchers
                            Just (_, _, InProgress _) -> browserKeyMapInProgressMatchers
                            Just (_, _, Existent _) -> browserKeyMapExistentMatchers
                        FileBrowserCursorSelectionFilterSelected -> browserKeyMapFilterMatchers

findActivations :: Seq KeyPress -> KeyPress -> [(Precedence, KeyMapping)] -> [Activation]
findActivations history kp mappings =
  sortActivations $ concatMap (`findExactActivations` mappings) $ tails $ toList $ history |> kp

findExactActivations :: [KeyPress] -> [(Precedence, KeyMapping)] -> [Activation]
findExactActivations history mappings =
  flip mapMaybe mappings $ \(p, m) ->
    case m of
      KeyMappingVtyExactly kp_ a ->
        case history of
          [kp] ->
            if keyPressMatch kp kp_
              then
                Just
                  Activation
                    { activationPrecedence = p,
                      activationPriority = PriorityMatchExact,
                      activationMatch = Seq.singleton kp,
                      activationName = actionName a,
                      activationFunc = actionFunc a
                    }
              else Nothing
          _ -> Nothing
      KeyMappingAnyTypeableChar a ->
        case history of
          [kp@(KeyPress k [])] ->
            case k of
              Vty.KChar c ->
                Just
                  Activation
                    { activationPrecedence = p,
                      activationPriority = PriorityMatchAnyChar,
                      activationMatch = Seq.singleton kp,
                      activationName = actionUsingName a,
                      activationFunc = actionUsingFunc a c
                    }
              _ -> Nothing
          _ -> Nothing
      KeyMappingCatchAll a ->
        case history of
          [] -> Nothing
          (kp : _) ->
            Just
              Activation
                { activationPrecedence = p,
                  activationPriority = PriorityCatchAll,
                  activationMatch = Seq.singleton kp,
                  activationName = actionName a,
                  activationFunc = actionFunc a
                }
      mc@(KeyMappingCombination _ _) ->
        let go ::
              [KeyPress] -> -- History
              KeyMapping ->
              Seq KeyPress -> -- Match
              Maybe Activation
            go hs km acc =
              case (hs, km) of
                ([], _) -> Nothing
                (hkp : _, KeyMappingCatchAll a) ->
                  Just
                    Activation
                      { activationPrecedence = p,
                        activationPriority = PriorityCatchAll,
                        activationMatch = acc |> hkp,
                        activationName = actionName a,
                        activationFunc = actionFunc a
                      }
                ([hkp], KeyMappingVtyExactly kp_ a) ->
                  if keyPressMatch hkp kp_
                    then
                      Just
                        Activation
                          { activationPrecedence = p,
                            activationPriority = PriorityMatchExact,
                            activationMatch = acc |> hkp,
                            activationName = actionName a,
                            activationFunc = actionFunc a
                          }
                    else Nothing
                ([hkp@(KeyPress hk _)], KeyMappingAnyTypeableChar a) ->
                  case hk of
                    Vty.KChar c ->
                      Just
                        Activation
                          { activationPrecedence = p,
                            activationPriority = PriorityMatchAnyChar,
                            activationMatch = acc |> hkp,
                            activationName = actionUsingName a,
                            activationFunc = actionUsingFunc a c
                          }
                    _ -> Nothing
                (hkp : hkps, KeyMappingCombination kp_ km_) ->
                  if keyPressMatch hkp kp_
                    then go hkps km_ (acc |> hkp)
                    else Nothing
                (_, _) -> Nothing
         in go history mc Seq.empty

keyPressMatch :: KeyPress -> KeyPress -> Bool
keyPressMatch (KeyPress k1 mods1) (KeyPress k2 mods2) = k1 == k2 && sort mods1 == sort mods2

data Activation = Activation
  { activationPrecedence :: !Precedence,
    activationPriority :: !Priority,
    activationMatch :: !(Seq KeyPress),
    activationName :: !ActionName,
    activationFunc :: !(SmosM ())
  }

sortActivations :: [Activation] -> [Activation]
sortActivations =
  sortOn
    ( \Activation {..} ->
        ( Ord.Down $ length activationMatch,
          Ord.Down activationPrecedence,
          Ord.Down activationPriority
        )
    )
