{-# OPTIONS_GHC -Wno-orphans #-}

module Smos.Notify.Gen where

import Data.GenValidity
import Data.GenValidity.Path ()
import Smos.Data.Gen ()
import Smos.Notify

instance GenValid NotificationEvent where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
