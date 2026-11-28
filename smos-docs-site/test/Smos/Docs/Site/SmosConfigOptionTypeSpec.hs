{-# LANGUAGE TypeApplications #-}

module Smos.Docs.Site.SmosConfigOptionTypeSpec (spec) where

import OptEnvConf
import OptEnvConf.Test
import qualified Smos.Archive.OptParse as Archive
import qualified Smos.Calendar.Import.OptParse as CalendarImport
import qualified Smos.GitHub.OptParse as GitHub
import qualified Smos.JobHunt.OptParse as JobHunt
import qualified Smos.Notify.OptParse as Notify
import qualified Smos.OptParse as Smos
import qualified Smos.Query.OptParse as Query
import qualified Smos.Scheduler.OptParse as Scheduler
import qualified Smos.Sync.Client.OptParse as Sync
import Test.Syd

-- The home-manager module configures all of these programs with a single
-- configuration file, so it needs one option type for all of their settings.
-- This package depends on all of them, so it can render that type.
spec :: Spec
spec =
  goldenParserNixOptionTypeSpec
    ( settingsParser @Smos.Instructions
        *> settingsParser @Archive.Instructions
        *> settingsParser @CalendarImport.Settings
        *> settingsParser @GitHub.Instructions
        *> settingsParser @JobHunt.Instructions
        *> settingsParser @Notify.Settings
        *> settingsParser @Query.Instructions
        *> settingsParser @Scheduler.Instructions
        *> settingsParser @Sync.Instructions
    )
    "smos-config-option-type.nix"
