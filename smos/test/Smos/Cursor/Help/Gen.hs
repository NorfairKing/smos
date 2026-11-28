{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Cursor.Help.Gen where

import Data.GenValidity
import Smos.Cursor.SmosFile.Gen ()
import Smos.Keys.Gen ()
import Smos.Types
import Smos.Types.Gen ()

instance GenValid KeyCombination where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid HelpCursor where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid HelpCursorSelection where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid KeyHelpCursor where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
