{-# LANGUAGE TypeApplications #-}

module Smos.Sync.Client.EnvSpec (spec) where

import Smos.Sync.Client.Env
import Smos.Sync.Client.Sync.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ClientStore
  genValidSpec @SyncFileMeta
