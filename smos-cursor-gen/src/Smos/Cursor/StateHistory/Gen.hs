{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Cursor.StateHistory.Gen where

import Cursor.Simple.List.NonEmpty.Gen ()
import Data.GenValidity
import Smos.Cursor.StateHistory
import Smos.Data.Gen ()
import Test.QuickCheck

instance GenValid StateHistoryCursor where
  -- This only makes cursors with the selection that the smart constructor picks, so no test sees another selection.
  -- Generate the selection too when a test needs one.
  genValid = genValid `suchThatMap` makeStateHistoryCursor
  shrinkValid = shrinkValidStructurally
