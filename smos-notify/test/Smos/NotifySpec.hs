{-# LANGUAGE TypeApplications #-}

module Smos.NotifySpec (spec) where

import Smos.Notify
import Smos.Notify.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Hashable

spec :: Spec
spec = do
  genValidSpec @NotificationEvent
  hashableSpec @NotificationEvent
