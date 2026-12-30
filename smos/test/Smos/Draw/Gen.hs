{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Draw.Gen where

import Smos.Draw
import TestImport

instance GenValid EntryStats where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
