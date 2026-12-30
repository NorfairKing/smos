{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Server.Handler.GetMonetisation
  ( serveGetMonetisation,
  )
where

import Control.Concurrent
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client as HTTP
import Smos.Server.Handler.Import
import StripeClient as Stripe

serveGetMonetisation :: ServerHandler (Maybe Monetisation)
serveGetMonetisation = do
  mm <- asks serverEnvMonetisationSettings
  forM mm $ \ms@MonetisationSettings {..} -> do
    price <- getStripePrice ms
    amount <- case priceUnitAmount price of
      Just (NonNull ua) -> pure ua
      _ -> throwError err500 {errBody = "Error while calling stripe: The price had no unit amount."}
    pure
      -- We don't send over the secret key, on purpose.
      Monetisation
        { monetisationStripePublishableKey = monetisationSettingsStripePublishableKey,
          monetisationStripePriceCurrency = Stripe.priceCurrency price,
          monetisationStripePricePerYear = amount
        }

getStripePrice :: MonetisationSettings -> ServerHandler Price
getStripePrice ms = do
  priceVar <- asks serverEnvPriceCache
  mPrice <- liftIO $ tryReadMVar priceVar
  case mPrice of
    -- Already cached, just return it
    Just price -> do
      logDebugN "Stripe price was already cached."
      pure price
    -- Not cached yet
    Nothing -> do
      logDebugN "Stripe price was not in cache yet, getting it from Stripe now."
      -- Get it from stripe
      price <- getStripePriceFromStripe ms
      -- Put in the cache for later
      liftIO $ putMVar priceVar price
      pure price

getStripePriceFromStripe :: MonetisationSettings -> ServerHandler Price
getStripePriceFromStripe MonetisationSettings {..} = do
  let config =
        Stripe.defaultConfiguration
          { configSecurityScheme = bearerAuthenticationSecurityScheme monetisationSettingsStripeSecretKey
          }
  let req = mkGetPricesPriceParameters monetisationSettingsStripePrice
  resp <- liftIO $ runWithConfiguration config $ getPricesPrice req
  case HTTP.responseBody resp of
    GetPricesPriceResponseError err -> throwError err500 {errBody = LB.fromStrict $ TE.encodeUtf8 $ T.pack (concat ["Something went wrong while parsing stripe's response:\n", T.unpack (T.pack err)])}
    GetPricesPriceResponseDefault err -> throwError err500 {errBody = mconcat ["Error while calling stripe:\n", JSON.encodePretty err]}
    GetPricesPriceResponse200 price -> do
      logDebugN $ T.pack $ concat ["Received this price from Stripe:\n", ppShow @Price price]
      pure price
