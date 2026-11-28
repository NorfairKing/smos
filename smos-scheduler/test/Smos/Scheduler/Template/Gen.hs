{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Scheduler.Template.Gen where

import Data.GenValidity
import Data.GenValidity.Text ()
import Smos.Scheduler.Template

instance GenValid Template

instance GenValid TemplatePiece
