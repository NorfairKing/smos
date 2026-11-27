{-# LANGUAGE TypeApplications #-}

module Smos.Directory.ArchiveSpec (spec) where

import Smos.Directory.Archive
import Smos.Directory.Archive.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @HideArchive
