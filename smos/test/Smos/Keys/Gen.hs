{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Keys.Gen where

import Graphics.Vty.Input.Events
import Smos.Data.Gen ()
import Smos.Keys
import Smos.Report.OptParse.Gen ()
import TestImport

instance GenValid Key

instance GenValid Modifier

instance GenValid KeyPress

instance GenValid MatcherConfig where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
