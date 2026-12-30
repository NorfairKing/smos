{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Server.Handler.PostStripeHook (servePostStripeHook) where

import Data.Aeson as JSON
import Data.Aeson.Encode.Pretty as JSON
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX
import Smos.Data (integerToNominalDiffTime)
import Smos.Server.Handler.Import as Smos
import StripeClient as Stripe

servePostStripeHook :: JSON.Value -> ServerHandler NoContent
servePostStripeHook value = do
  logDebugNS "stripe-hook" $
    T.unlines
      [ "Got a request from Stripe:",
        TE.decodeUtf8 $ LB.toStrict $ JSON.encodePretty value
      ]
  case JSON.parseEither parseJSON value of
    Left err -> throwError $ err400 {errBody = LB.fromStrict $ TE.encodeUtf8 $ T.pack (concat ["Failed to parse event value from stripe: ", T.unpack (T.pack err)])}
    Right event -> do
      let fullfillWith :: (FromJSON a) => (a -> ServerHandler ()) -> ServerHandler ()
          fullfillWith func = case parseEither parseJSON (toJSON (notificationEventDataObject (eventData event))) of
            Left err -> throwError $ err400 {errBody = LB.fromStrict $ TE.encodeUtf8 $ T.pack (concat ["Failed to parse event data in event with id ", T.unpack (eventId event), ": ", T.unpack (T.pack err)])}
            Right r -> func r
      case eventType event of
        "customer.subscription.created" -> fullfillWith fullfillSubscription
        "customer.subscription.updated" -> fullfillWith fullfillSubscription
        "customer.subscription.deleted" -> fullfillWith fullfillSubscription
        t -> logInfoNS "stripe-hook" $ T.pack (concat ["Not handling event of type: ", T.unpack (T.pack (show @Text t))])
  pure NoContent

-- | Update the subscription date when the subscription has been updated
fullfillSubscription :: Stripe.Subscription -> ServerHandler ()
fullfillSubscription subscription = do
  -- We don't want to do anything with subscriptions for other products.
  case KM.lookup "product" $ subscriptionMetadata subscription of
    Nothing -> logInfoNS "stripe-hook" "Not fulfilling subscription without product."
    Just "smos" -> do
      logInfoNS "stripe-hook" $ T.pack $ unlines ["fulfilling subscription:", ppShow @Stripe.Subscription subscription]
      customerId_ <- case subscriptionCustomer subscription of
        SubscriptionCustomer'Text cid -> pure cid
        SubscriptionCustomer'Customer c -> pure $ customerId c
        SubscriptionCustomer'DeletedCustomer _ -> throwError err400 {errBody = "Customer in subscription was a deleted customer."}

      -- Try to find the corresponding stripe customer so that we can figure out the user that this subscription belongs to
      mStripeCustomer <- runDB $ selectFirst [StripeCustomerCustomer ==. customerId_] [Desc StripeCustomerId]
      uid <- case mStripeCustomer of
        Nothing -> throwError err404 {errBody = LB.fromStrict $ TE.encodeUtf8 $ T.pack (concat ["No stripe customer with this id found in the database: ", T.unpack customerId_])}
        Just (Entity _ sc) -> pure $ stripeCustomerUser sc

      -- If the subscription has ended, use that date instead.
      let endtime = case subscriptionEndedAt subscription of
            Just (NonNull end) -> end
            _ -> subscriptionCurrentPeriodEnd subscription

      let end = posixSecondsToUTCTime $ integerToNominalDiffTime (toInteger endtime)
      void $
        runDB $
          upsertBy
            (UniqueSubscriptionUser uid)
            ( Smos.Subscription
                { subscriptionUser = uid,
                  subscriptionEnd = end
                }
            )
            [ SubscriptionEnd =. end
            ]
    Just otherProduct -> logInfoNS "stripe-hook" $ T.pack (concat ["Not fulfilling subscription for other product: ", T.unpack (TE.decodeUtf8 (LB.toStrict (JSON.encodePretty otherProduct)))])
