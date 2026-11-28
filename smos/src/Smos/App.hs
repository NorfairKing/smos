{-# LANGUAGE RecordWildCards #-}

module Smos.App
  ( mkSmosApp,
    buildInitialState,
    initStateWithCursor,
  )
where

import Brick.Main as B
import Brick.Types as B
import qualified Control.Monad.Trans.Resource as Resource (InternalState)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Sequence (Seq (..), (|>))
import qualified Data.Sequence as Seq
import Data.Time
import Data.Time.Zones
import qualified Graphics.Vty as Vty
import Path
import Smos.Actions.File
import Smos.Activation
import Smos.Data (renderSmosFileParseError)
import Smos.Draw
import Smos.Keys
import Smos.Style
import Smos.Types
import System.Exit
import UnliftIO.Resource

mkSmosApp :: Resource.InternalState -> Path Abs Dir -> SmosConfig -> App SmosState SmosEvent ResourceName
mkSmosApp res workflowDir sc =
  App
    { appDraw = smosDraw workflowDir sc,
      appChooseCursor = smosChooseCursor,
      appHandleEvent = smosHandleEvent res sc,
      appStartEvent = smosStartEvent,
      appAttrMap = defaultAttrMap
    }

smosChooseCursor :: s -> [CursorLocation ResourceName] -> Maybe (CursorLocation ResourceName)
smosChooseCursor _ = showCursorNamed ResourceNameTextCursor

smosHandleEvent :: Resource.InternalState -> SmosConfig -> Event -> EventM ResourceName SmosState ()
smosHandleEvent res cf e = do
  s <- get :: EventM ResourceName SmosState SmosState
  let func =
        case keyMapFunc s e (smosConfigKeyMap cf) of
          EventResultNothingActivated ->
            case e of
              B.VtyEvent (Vty.EvKey ek mods) ->
                let kp = KeyPress ek mods
                 in recordKeyPress kp
              _ -> pure ()
          EventResultKeyActivated func_ -> do
            modify (\s_ -> s_ {smosStateErrorMessages = []}) -- Clear error messages only on an activated keypress
            func_
            clearKeyHistory
          EventResultActivated func_ -> func_
  (a, errs) <- runSmosM res cf func
  modify (\s_ -> s_ {smosStateErrorMessages = smosStateErrorMessages s_ ++ errs})
  pure a
  where
    recordKeyPress :: KeyPress -> SmosM ()
    recordKeyPress kp = modify $ \ss -> ss {smosStateKeyHistory = smosStateKeyHistory ss |> kp}
    clearKeyHistory :: SmosM ()
    clearKeyHistory = modify $ \ss -> ss {smosStateKeyHistory = Seq.empty}

keyMapFunc :: SmosState -> Event -> KeyMap -> EventResult
keyMapFunc s e km = handleRaw $ currentKeyMappings km $ smosStateCursor s
  where
    handleRaw :: [(Precedence, KeyMapping)] -> EventResult
    handleRaw m =
      case e of
        VtyEvent vtye ->
          case vtye of
            Vty.EvKey k mods ->
              case NE.nonEmpty $ findActivations (smosStateKeyHistory s) (KeyPress k mods) m of
                Nothing -> EventResultNothingActivated
                Just nems@(a :| _) ->
                  EventResultKeyActivated $ do
                    modify
                      ( \ss ->
                          let dbi = smosStateDebugInfo ss
                              dbi' = dbi {debugInfoLastMatches = Just $ NE.map activationDebug nems}
                           in ss {smosStateDebugInfo = dbi'}
                      )
                    activationFunc a
            _ -> EventResultNothingActivated
        AppEvent se ->
          case se of
            SmosEventUpdateTime ->
              EventResultActivated $ do
                now <- liftIO getCurrentTime
                modify
                  ( \s_ ->
                      s_
                        { smosStateNow = now,
                          smosStateCursor = editorCursorUpdateTime (smosStateTimeZone s_) now $ smosStateCursor s_
                        }
                  )
            SmosEventSaveFile -> EventResultActivated saveCurrentSmosFile
        _ -> EventResultNothingActivated

data EventResult
  = EventResultKeyActivated !(SmosM ())
  | EventResultActivated !(SmosM ())
  | EventResultNothingActivated

activationDebug :: Activation -> ActivationDebug
activationDebug Activation {..} =
  ActivationDebug
    { activationDebugPrecedence = activationPrecedence,
      activationDebugPriority = activationPriority,
      activationDebugMatch = activationMatch,
      activationDebugName = activationName
    }

smosStartEvent :: EventM n s ()
smosStartEvent = pure ()

buildInitialState :: StartingPath -> ResourceT IO SmosState
buildInitialState p = do
  mErrOrEC <- startEditorCursor p
  case mErrOrEC of
    Nothing -> liftIO $ die "Failed to lock. Has this file already been opened in another instance of smos?"
    Just errOrEC -> case errOrEC of
      Left err -> liftIO $ die (renderSmosFileParseError err)
      Right ec -> do
        zone <- liftIO loadLocalTZ
        now <- liftIO getCurrentTime
        pure $ initStateWithCursor zone now ec

initStateWithCursor :: TZ -> UTCTime -> EditorCursor -> SmosState
initStateWithCursor zone now ec =
  SmosState
    { smosStateNow = now,
      smosStateTimeZone = zone,
      smosStateCursor = ec,
      smosStateKeyHistory = Empty,
      smosStateAsyncs = [],
      smosStateErrorMessages = [],
      smosStateDebugInfo =
        DebugInfo
          { debugInfoLastMatches = Nothing
          }
    }
