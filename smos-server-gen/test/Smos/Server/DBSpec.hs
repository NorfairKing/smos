{-# LANGUAGE TypeApplications #-}

module Smos.Server.DBSpec (spec) where

import Data.Time.Zones.All
import Smos.Data.Gen ()
import Smos.Server.DB
import Test.Syd
import Test.Syd.Persistent.Sqlite
import Test.Syd.Validity.Persist

spec :: Spec
spec = do
  persistSpec @TZLabel
  sqliteMigrationSucceedsSpec "test_resources/migration.sql" serverAutoMigration
