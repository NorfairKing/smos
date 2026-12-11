{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.OptParse where

import Autodocodec
import Data.List
import Data.Maybe
import qualified Data.Text as T
import OptEnvConf
import Paths_smos (version)
import Smos.Actions
import Smos.CLI.OptParse
import Smos.Keys
import Smos.OptParse.Bare (editorParser)
import qualified Smos.Report.OptParse as Report
import Smos.Types
import System.Exit (die)

getInstructions :: SmosConfig -> IO (Maybe StartingPath, SmosConfig)
getInstructions sc@SmosConfig {..} = do
  Instructions msp Settings {..} mEditor <- runSettingsParser version "Smos TUI editor"
  keyMap <-
    case combineKeymap smosConfigKeyMap settingsKeybindings of
      CombErr errs -> die $ unlines $ map prettyCombError errs
      Combined keyMap -> pure keyMap
  let SmosConfig _ _ _ _ _ = undefined
  let sc' =
        sc
          { smosConfigKeyMap = keyMap,
            smosConfigReportSettings = settingsReportSettings,
            smosConfigExplainerMode = fromMaybe smosConfigExplainerMode settingsExplainerMode,
            smosConfigSandboxMode = fromMaybe smosConfigSandboxMode settingSandboxMode,
            smosConfigEditor = mEditor <|> smosConfigEditor
          }
  pure (msp, sc')

combineKeymap :: KeyMap -> Maybe KeybindingsConfiguration -> Comb KeyMap
combineKeymap km = \case
  Nothing -> pure km
  (Just kbc) ->
    let KeyMap _ _ _ _ _ = undefined
        startingPoint =
          case keybindingsConfigurationReset kbc of
            Just True -> mempty
            Just False -> km
            Nothing -> km
     in KeyMap
          <$> combineFileKeymap (keyMapFileKeyMap startingPoint) (keybindingsConfigurationFileKeyConfig kbc)
          <*> combineBrowserKeyMap (keyMapBrowserKeyMap startingPoint) (keybindingsConfigurationBrowserKeyConfig kbc)
          <*> combineReportsKeymap (keyMapReportsKeyMap startingPoint) (keybindingsConfigurationReportsKeyConfig kbc)
          <*> combineHelpKeymap (keyMapHelpKeyMap startingPoint) (keybindingsConfigurationHelpKeyConfig kbc)
          <*> combineKeyMappings (keyMapAnyKeyMap startingPoint) (keybindingsConfigurationAnyKeyConfig kbc)

combineFileKeymap :: FileKeyMap -> Maybe FileKeyConfigs -> Comb FileKeyMap
combineFileKeymap fkm = \case
  Nothing -> pure fkm
  (Just fkc) ->
    let FileKeyMap _ _ _ _ _ _ _ _ _ _ = undefined
     in FileKeyMap
          <$> combineKeyMappings (fileKeyMapEmptyMatchers fkm) (fileKeyConfigsEmptyKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapEntryMatchers fkm) (fileKeyConfigsEntryKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapHeaderMatchers fkm) (fileKeyConfigsHeaderKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapContentsMatchers fkm) (fileKeyConfigsContentsKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapTimestampsMatchers fkm) (fileKeyConfigsTimestampsKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapPropertiesMatchers fkm) (fileKeyConfigsPropertiesKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapStateHistoryMatchers fkm) (fileKeyConfigsStateHistoryKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapTagsMatchers fkm) (fileKeyConfigsTagsKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapLogbookMatchers fkm) (fileKeyConfigsLogbookKeyConfigs fkc)
          <*> combineKeyMappings (fileKeyMapAnyMatchers fkm) (fileKeyConfigsAnyKeyConfigs fkc)

combineBrowserKeyMap :: BrowserKeyMap -> Maybe BrowserKeyConfigs -> Comb BrowserKeyMap
combineBrowserKeyMap bkm = \case
  Nothing -> pure bkm
  (Just bkc) ->
    let BrowserKeyMap _ _ _ _ _ = undefined
     in BrowserKeyMap
          <$> combineKeyMappings (browserKeyMapExistentMatchers bkm) (browserKeyConfigsExistentKeyConfigs bkc)
          <*> combineKeyMappings (browserKeyMapInProgressMatchers bkm) (browserKeyConfigsInProgressKeyConfigs bkc)
          <*> combineKeyMappings (browserKeyMapEmptyMatchers bkm) (browserKeyConfigsEmptyKeyConfigs bkc)
          <*> combineKeyMappings (browserKeyMapFilterMatchers bkm) (browserKeyConfigsFilterKeyConfigs bkc)
          <*> combineKeyMappings (browserKeyMapAnyMatchers bkm) (browserKeyConfigsAnyKeyConfigs bkc)

combineReportsKeymap :: ReportsKeyMap -> Maybe ReportsKeyConfigs -> Comb ReportsKeyMap
combineReportsKeymap rkm = \case
  Nothing -> pure rkm
  (Just rkc) ->
    ReportsKeyMap
      <$> combineNextActionReportKeyMap (reportsKeymapNextActionReportKeyMap rkm) (reportsKeyConfigsNextActionReportKeyConfigs rkc)
      <*> combineWaitingReportKeyMap (reportsKeymapWaitingReportKeyMap rkm) (reportsKeyConfigsWaitingReportKeyConfigs rkc)
      <*> combineOngoingReportKeyMap (reportsKeymapOngoingReportKeyMap rkm) (reportsKeyConfigsOngoingReportKeyConfigs rkc)
      <*> combineTimestampsReportKeyMap (reportsKeymapTimestampsReportKeyMap rkm) (reportsKeyConfigsTimestampsReportKeyConfigs rkc)
      <*> combineStuckReportKeyMap (reportsKeymapStuckReportKeyMap rkm) (reportsKeyConfigsStuckReportKeyConfigs rkc)
      <*> combineWorkReportKeyMap (reportsKeymapWorkReportKeyMap rkm) (reportsKeyConfigsWorkReportKeyConfigs rkc)
      <*> combineKeyMappings (reportsKeymapAnyMatchers rkm) (reportsKeyConfigsAnyReportKeyConfigs rkc)

combineNextActionReportKeyMap :: NextActionReportKeyMap -> Maybe NextActionReportKeyConfigs -> Comb NextActionReportKeyMap
combineNextActionReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    NextActionReportKeyMap
      <$> combineKeyMappings (nextActionReportKeyMapMatchers narkm) (nextActionReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (nextActionReportKeyMapSearchMatchers narkm) (nextActionReportKeyConfigsSearchKeyConfigs narkc)
      <*> combineKeyMappings (nextActionReportKeyMapAnyMatchers narkm) (nextActionReportKeyConfigsAnyKeyConfigs narkc)

combineWaitingReportKeyMap :: WaitingReportKeyMap -> Maybe WaitingReportKeyConfigs -> Comb WaitingReportKeyMap
combineWaitingReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    WaitingReportKeyMap
      <$> combineKeyMappings (waitingReportKeyMapMatchers narkm) (waitingReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (waitingReportKeyMapSearchMatchers narkm) (waitingReportKeyConfigsSearchKeyConfigs narkc)
      <*> combineKeyMappings (waitingReportKeyMapAnyMatchers narkm) (waitingReportKeyConfigsAnyKeyConfigs narkc)

combineOngoingReportKeyMap :: OngoingReportKeyMap -> Maybe OngoingReportKeyConfigs -> Comb OngoingReportKeyMap
combineOngoingReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    OngoingReportKeyMap
      <$> combineKeyMappings (ongoingReportKeyMapMatchers narkm) (ongoingReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (ongoingReportKeyMapSearchMatchers narkm) (ongoingReportKeyConfigsSearchKeyConfigs narkc)
      <*> combineKeyMappings (ongoingReportKeyMapAnyMatchers narkm) (ongoingReportKeyConfigsAnyKeyConfigs narkc)

combineTimestampsReportKeyMap :: TimestampsReportKeyMap -> Maybe TimestampsReportKeyConfigs -> Comb TimestampsReportKeyMap
combineTimestampsReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    TimestampsReportKeyMap
      <$> combineKeyMappings (timestampsReportKeyMapMatchers narkm) (timestampsReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (timestampsReportKeyMapSearchMatchers narkm) (timestampsReportKeyConfigsSearchKeyConfigs narkc)
      <*> combineKeyMappings (timestampsReportKeyMapAnyMatchers narkm) (timestampsReportKeyConfigsAnyKeyConfigs narkc)

combineStuckReportKeyMap :: StuckReportKeyMap -> Maybe StuckReportKeyConfigs -> Comb StuckReportKeyMap
combineStuckReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    StuckReportKeyMap
      <$> combineKeyMappings (stuckReportKeyMapMatchers narkm) (stuckReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (stuckReportKeyMapAnyMatchers narkm) (stuckReportKeyConfigsAnyKeyConfigs narkc)

combineWorkReportKeyMap :: WorkReportKeyMap -> Maybe WorkReportKeyConfigs -> Comb WorkReportKeyMap
combineWorkReportKeyMap narkm = \case
  Nothing -> pure narkm
  (Just narkc) ->
    WorkReportKeyMap
      <$> combineKeyMappings (workReportKeyMapMatchers narkm) (workReportKeyConfigsNormalKeyConfigs narkc)
      <*> combineKeyMappings (workReportKeyMapSearchMatchers narkm) (workReportKeyConfigsSearchKeyConfigs narkc)
      <*> combineKeyMappings (workReportKeyMapAnyMatchers narkm) (workReportKeyConfigsAnyKeyConfigs narkc)

combineHelpKeymap :: HelpKeyMap -> Maybe HelpKeyConfigs -> Comb HelpKeyMap
combineHelpKeymap hkm = \case
  Nothing -> pure hkm
  (Just hkc) ->
    HelpKeyMap
      <$> combineKeyMappings (helpKeyMapHelpMatchers hkm) (helpKeyConfigsConfigs hkc)
      <*> combineKeyMappings (helpKeyMapSearchMatchers hkm) (helpKeyConfigsSearchKeyConfigs hkc)
      <*> combineKeyMappings (helpKeyMapAnyMatchers hkm) (helpKeyConfigsAnyKeyConfigs hkc)

combineKeyMappings :: KeyMappings -> Maybe KeyConfigs -> Comb KeyMappings
combineKeyMappings kms = \case
  Nothing -> pure kms
  (Just kcs) -> (++ kms) <$> traverse go (unKeyConfigs kcs)
    where
      go :: KeyConfig -> Comb KeyMapping
      go KeyConfig {..} =
        case keyConfigMatcher of
          MatcherConfigKeyPress kp ->
            KeyMappingVtyExactly kp
              <$> case findAction keyConfigAction of
                Just (AnyActionPlain a) -> pure a
                Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
          MatcherConfigCatchAll ->
            KeyMappingCatchAll
              <$> case findAction keyConfigAction of
                Just (AnyActionPlain a) -> pure a
                Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
          MatcherConfigAnyChar ->
            KeyMappingAnyTypeableChar
              <$> case findAction keyConfigAction of
                Just (AnyActionUsingChar a) -> pure a
                Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
          MatcherConfigCombination kp mc ->
            let go' :: MatcherConfig -> Comb KeyMapping
                go' =
                  \case
                    MatcherConfigKeyPress kp_ ->
                      KeyMappingVtyExactly kp_
                        <$> case findAction keyConfigAction of
                          Just (AnyActionPlain a) -> pure a
                          Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                          Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
                    MatcherConfigAnyChar ->
                      KeyMappingAnyTypeableChar
                        <$> case findAction keyConfigAction of
                          Just (AnyActionUsingChar a) -> pure a
                          Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                          Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
                    MatcherConfigCatchAll ->
                      KeyMappingCatchAll
                        <$> case findAction keyConfigAction of
                          Just (AnyActionPlain a) -> pure a
                          Just _ -> CombErr [CombineErrorActionWrongType keyConfigAction]
                          Nothing -> CombErr [CombineErrorActionNotFound keyConfigAction]
                    MatcherConfigCombination kp_ mc__ -> KeyMappingCombination kp_ <$> go' mc__
             in KeyMappingCombination kp <$> go' mc
      findAction :: ActionName -> Maybe AnyAction
      findAction an = find ((== an) . anyActionName) allActions

prettyCombError :: CombineError -> String
prettyCombError = \case
  (CombineErrorActionNotFound a) -> unwords ["Action not found:", T.unpack $ unActionName a]
  (CombineErrorActionWrongType a) ->
    unwords ["Action found, but of the wrong type:", T.unpack $ unActionName a]

data KeybindingsConfiguration = KeybindingsConfiguration
  { keybindingsConfigurationReset :: !(Maybe Bool),
    keybindingsConfigurationFileKeyConfig :: !(Maybe FileKeyConfigs),
    keybindingsConfigurationBrowserKeyConfig :: !(Maybe BrowserKeyConfigs),
    keybindingsConfigurationReportsKeyConfig :: !(Maybe ReportsKeyConfigs),
    keybindingsConfigurationHelpKeyConfig :: !(Maybe HelpKeyConfigs),
    keybindingsConfigurationAnyKeyConfig :: !(Maybe KeyConfigs)
  }

instance HasParser KeybindingsConfiguration where
  settingsParser = parseKeybindingsConfiguration

{-# ANN parseKeybindingsConfiguration ("NOCOVER" :: String) #-}
parseKeybindingsConfiguration :: OptEnvConf.Parser KeybindingsConfiguration
parseKeybindingsConfiguration = do
  keybindingsConfigurationReset <-
    setting
      [ help "Whether to reset all keybindings. Set this to false to add keys, set this to true to replace keys.",
        conf "reset"
      ]
  keybindingsConfigurationFileKeyConfig <-
    setting
      [ help "Keybindings for the file context",
        conf "file"
      ]
  keybindingsConfigurationBrowserKeyConfig <-
    setting
      [ help "Keybindings for the file browser context",
        conf "browser"
      ]
  keybindingsConfigurationReportsKeyConfig <-
    setting
      [ help "Keybindings for the reports context",
        conf "reports"
      ]
  keybindingsConfigurationHelpKeyConfig <-
    setting
      [ help "Keybindings for the help context",
        conf "help"
      ]
  keybindingsConfigurationAnyKeyConfig <-
    setting
      [ help "Keybindings for any context",
        conf "any"
      ]
  pure KeybindingsConfiguration {..}

data FileKeyConfigs = FileKeyConfigs
  { fileKeyConfigsEmptyKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsEntryKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsHeaderKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsContentsKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsTimestampsKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsPropertiesKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsStateHistoryKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsTagsKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsLogbookKeyConfigs :: !(Maybe KeyConfigs),
    fileKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec FileKeyConfigs where
  codec =
    object "FileKeyConfigs" $
      FileKeyConfigs
        <$> optionalFieldOrNull "empty" "Keybindings for when the file is empty"
          .= fileKeyConfigsEmptyKeyConfigs
        <*> optionalFieldOrNull "entry" "Keybindings for when an entry is selected"
          .= fileKeyConfigsEntryKeyConfigs
        <*> optionalFieldOrNull "header" "Keybindings for when an header is selected"
          .= fileKeyConfigsHeaderKeyConfigs
        <*> optionalFieldOrNull "contents" "Keybindings for when an contents is selected"
          .= fileKeyConfigsContentsKeyConfigs
        <*> optionalFieldOrNull "timestamps" "Keybindings for when a timestamps are selected"
          .= fileKeyConfigsTimestampsKeyConfigs
        <*> optionalFieldOrNull "properties" "Keybindings for when a properties are selected"
          .= fileKeyConfigsPropertiesKeyConfigs
        <*> optionalFieldOrNull "state-history" "Keybindings for when a state history is selected"
          .= fileKeyConfigsStateHistoryKeyConfigs
        <*> optionalFieldOrNull "tags" "Keybindings for when a tags are selected"
          .= fileKeyConfigsTagsKeyConfigs
        <*> optionalFieldOrNull "logbook" "Keybindings for when a logbook is selected"
          .= fileKeyConfigsLogbookKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings that match in any file subcontext"
          .= fileKeyConfigsAnyKeyConfigs

data BrowserKeyConfigs = BrowserKeyConfigs
  { browserKeyConfigsExistentKeyConfigs :: !(Maybe KeyConfigs),
    browserKeyConfigsInProgressKeyConfigs :: !(Maybe KeyConfigs),
    browserKeyConfigsEmptyKeyConfigs :: !(Maybe KeyConfigs),
    browserKeyConfigsFilterKeyConfigs :: !(Maybe KeyConfigs),
    browserKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec BrowserKeyConfigs where
  codec =
    object "BrowserKeyConfigs" $
      BrowserKeyConfigs
        <$> optionalFieldOrNull "existent" "Keybindings for when an existing file or directory is selected"
          .= browserKeyConfigsExistentKeyConfigs
        <*> optionalFieldOrNull "in-progress" "Keybindings for when an in-progress file or directory is selected"
          .= browserKeyConfigsInProgressKeyConfigs
        <*> optionalFieldOrNull "empty" "Keybindings for when the directory being browsed is empty"
          .= browserKeyConfigsEmptyKeyConfigs
        <*> optionalFieldOrNull "filter" "Keybindings for when file browser's filter bar is selected"
          .= browserKeyConfigsFilterKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for any of the other file browser situations"
          .= browserKeyConfigsAnyKeyConfigs

data ReportsKeyConfigs = ReportsKeyConfigs
  { reportsKeyConfigsNextActionReportKeyConfigs :: !(Maybe NextActionReportKeyConfigs),
    reportsKeyConfigsWaitingReportKeyConfigs :: !(Maybe WaitingReportKeyConfigs),
    reportsKeyConfigsOngoingReportKeyConfigs :: !(Maybe OngoingReportKeyConfigs),
    reportsKeyConfigsTimestampsReportKeyConfigs :: !(Maybe TimestampsReportKeyConfigs),
    reportsKeyConfigsStuckReportKeyConfigs :: !(Maybe StuckReportKeyConfigs),
    reportsKeyConfigsWorkReportKeyConfigs :: !(Maybe WorkReportKeyConfigs),
    reportsKeyConfigsAnyReportKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec ReportsKeyConfigs where
  codec =
    object "ReportsKeyConfigs" $
      ReportsKeyConfigs
        <$> optionalFieldOrNull "next-action" "Keybindings for the interactive next action report"
          .= reportsKeyConfigsNextActionReportKeyConfigs
        <*> optionalFieldOrNull "waiting" "Keybindings for the interactive waiting report"
          .= reportsKeyConfigsWaitingReportKeyConfigs
        <*> optionalFieldOrNull "ongoing" "Keybindings for the interactive ongoing report"
          .= reportsKeyConfigsOngoingReportKeyConfigs
        <*> optionalFieldOrNull "timestamps" "Keybindings for the interactive timestamps report"
          .= reportsKeyConfigsTimestampsReportKeyConfigs
        <*> optionalFieldOrNull "stuck" "Keybindings for the interactive stuck projects report"
          .= reportsKeyConfigsStuckReportKeyConfigs
        <*> optionalFieldOrNull "work" "Keybindings for the interactive work report"
          .= reportsKeyConfigsWorkReportKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in any report"
          .= reportsKeyConfigsAnyReportKeyConfigs

data NextActionReportKeyConfigs = NextActionReportKeyConfigs
  { nextActionReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    nextActionReportKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    nextActionReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec NextActionReportKeyConfigs where
  codec =
    object "NextActionReportKeyConfigs" $
      NextActionReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the next-action report"
          .= nextActionReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "search" "Keybindings for the search in the next-action report"
          .= nextActionReportKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the next-action report"
          .= nextActionReportKeyConfigsAnyKeyConfigs

data WaitingReportKeyConfigs = WaitingReportKeyConfigs
  { waitingReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    waitingReportKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    waitingReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec WaitingReportKeyConfigs where
  codec =
    object "WaitingReportKeyConfigs" $
      WaitingReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the waiting report"
          .= waitingReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "search" "Keybindings for the search in the waiting report"
          .= waitingReportKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the waiting report"
          .= waitingReportKeyConfigsAnyKeyConfigs

data OngoingReportKeyConfigs = OngoingReportKeyConfigs
  { ongoingReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    ongoingReportKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    ongoingReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec OngoingReportKeyConfigs where
  codec =
    object "OngoingReportKeyConfigs" $
      OngoingReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the ongoing report"
          .= ongoingReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "search" "Keybindings for the search in the ongoing report"
          .= ongoingReportKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the ongoing report"
          .= ongoingReportKeyConfigsAnyKeyConfigs

data TimestampsReportKeyConfigs = TimestampsReportKeyConfigs
  { timestampsReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    timestampsReportKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    timestampsReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec TimestampsReportKeyConfigs where
  codec =
    object "TimestampsReportKeyConfigs" $
      TimestampsReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the timestamps report"
          .= timestampsReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "search" "Keybindings for the search in the timestamps report"
          .= timestampsReportKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the timestamps report"
          .= timestampsReportKeyConfigsAnyKeyConfigs

data StuckReportKeyConfigs = StuckReportKeyConfigs
  { stuckReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    stuckReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec StuckReportKeyConfigs where
  codec =
    object "StuckReportKeyConfigs" $
      StuckReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the stuck report"
          .= stuckReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the stuck report"
          .= stuckReportKeyConfigsAnyKeyConfigs

data WorkReportKeyConfigs = WorkReportKeyConfigs
  { workReportKeyConfigsNormalKeyConfigs :: !(Maybe KeyConfigs),
    workReportKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    workReportKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec WorkReportKeyConfigs where
  codec =
    object "WorkReportKeyConfigs" $
      WorkReportKeyConfigs
        <$> optionalFieldOrNull "normal" "Keybindings for interacting with the work report"
          .= workReportKeyConfigsNormalKeyConfigs
        <*> optionalFieldOrNull "search" "Keybindings for the search in the work report"
          .= workReportKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any point in the work report"
          .= workReportKeyConfigsAnyKeyConfigs

data HelpKeyConfigs = HelpKeyConfigs
  { helpKeyConfigsConfigs :: !(Maybe KeyConfigs),
    helpKeyConfigsSearchKeyConfigs :: !(Maybe KeyConfigs),
    helpKeyConfigsAnyKeyConfigs :: !(Maybe KeyConfigs)
  }

instance HasCodec HelpKeyConfigs where
  codec =
    object "HelpKeyConfigs" $
      HelpKeyConfigs
        <$> optionalFieldOrNull "help" "Keybindings for when in the help screen"
          .= helpKeyConfigsConfigs
        <*> optionalFieldOrNull "search" "Keybindings for when the search bar is selected within the help screen"
          .= helpKeyConfigsSearchKeyConfigs
        <*> optionalFieldOrNull "any" "Keybindings for at any time in the help screen"
          .= helpKeyConfigsAnyKeyConfigs

newtype KeyConfigs = KeyConfigs
  { unKeyConfigs :: [KeyConfig]
  }

instance HasCodec KeyConfigs where
  codec = named "KeyConfigs" $ dimapCodec KeyConfigs unKeyConfigs codec

data KeyConfig = KeyConfig
  { keyConfigMatcher :: !MatcherConfig,
    keyConfigAction :: !ActionName
  }

instance HasCodec KeyConfig where
  codec =
    named "KeyConfig" $
      object "KeyConfig" $
        KeyConfig
          <$> requiredField "key" "The key to match"
            .= keyConfigMatcher
          <*> requiredField "action" "The name of the action to perform when the key is matched"
            .= keyConfigAction

data Settings = Settings
  { settingsKeybindings :: !(Maybe KeybindingsConfiguration),
    settingsReportSettings :: !Report.ReportSettings,
    settingsExplainerMode :: !(Maybe Bool),
    settingSandboxMode :: !(Maybe Bool)
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: OptEnvConf.Parser Settings
parseSettings = do
  settingsKeybindings <- optional settingsParser
  settingsReportSettings <- settingsParser
  settingsExplainerMode <-
    optional $
      setting
        [ help "Activate explainer mode to show what is happening",
          switch True,
          value False,
          reader exists,
          long "explainer-mode",
          conf "explainer-mode",
          env "EXPLAINER_MODE",
          metavar "ANY"
        ]
  settingSandboxMode <-
    optional $
      setting
        [ help "Activate sandbox mode to ensure that smos can only edit smos files",
          switch True,
          value False,
          reader exists,
          long "explainer-mode",
          conf "explainer-mode",
          env "EXPLAINER_MODE",
          metavar "ANY"
        ]

  pure Settings {..}

data Instructions
  = Instructions !(Maybe StartingPath) !Settings !(Maybe String)

instance HasParser Instructions where
  settingsParser =
    withSmosConfig (Instructions <$> optional settingsParser <*> settingsParser)
      <*> editorParser

data CombineError
  = CombineErrorActionNotFound !ActionName
  | CombineErrorActionWrongType !ActionName

data Comb a
  = Combined !a
  | CombErr ![CombineError]

instance Functor Comb where
  fmap f (Combined a) = Combined (f a)
  fmap _ (CombErr errs) = CombErr errs

instance Applicative Comb where
  pure = Combined
  cfa <*> ca =
    case (cfa, ca) of
      (Combined f, Combined a) -> Combined (f a)
      (CombErr err1, CombErr err2) -> CombErr $ err1 ++ err2
      (CombErr err1, _) -> CombErr err1
      (_, CombErr err2) -> CombErr err2
