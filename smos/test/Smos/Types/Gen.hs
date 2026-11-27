{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Types.Gen where

import Smos.Types
import TestImport

instance GenValid ActionName where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
