{-# LANGUAGE TypeApplications #-}

module Smos.APISpec (spec) where

import Data.UUID.Typed (UUID)
import Path
import Smos.API
import Smos.API.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson
import Test.Syd.Validity.Persist

spec :: Spec
spec = do
  genValidSpec @Booking
  genValidSpec @BookingSettings
  genValidSpec @SubscriptionStatus
  genValidSpec @Login
  genValidSpec @UserPermissions
  genValidSpec @Username
  genValidSpec @Register
  genValidSpec @SyncFile
  genValidSpec @SyncRequest
  genValidSpec @SyncResponse
  genValidSpec @BackupInfo
  genValidSpec @UserInfo
  jsonSpec @AuthNCookie
  jsonSpec @Monetisation
  jsonSpec @Register
  jsonSpec @Login
  jsonSpec @UserPermissions
  jsonSpec @SubscriptionStatus
  jsonSpec @InitiateStripeCheckoutSession
  jsonSpec @InitiatedCheckoutSession
  jsonSpec @BackupInfo
  jsonSpec @SyncRequest
  jsonSpec @SyncResponse
  jsonSpec @BookingSettings
  jsonSpec @BookingSlots
  jsonSpec @Booking
  jsonSpec @UserInfo
  genValidSpec @AuthNCookie
  genValidSpec @Monetisation
  genValidSpec @InitiateStripeCheckoutSession
  genValidSpec @InitiatedCheckoutSession
  genValidSpec @BookingSlots
  persistSpec @(Path Rel File)
  persistSpec @(UUID SyncServer)
