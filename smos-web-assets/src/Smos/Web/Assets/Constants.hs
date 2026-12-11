{-# LANGUAGE TemplateHaskell #-}

module Smos.Web.Assets.Constants where

import Language.Haskell.TH
import System.Environment

development :: Bool
development =
  $( do
       -- [allow:HsOptEnvConfOnly] The build environment sets this, and Template Haskell reads it at compile time, before any settings parser could run.
       md <- runIO $ lookupEnv "DEVELOPMENT"
       fmap ConE $ case md of
         Nothing -> pure 'False
         Just _ -> do
           runIO $ putStrLn "WARNING: BUILDING SMOS_WEB_SERVER IN DEVELOPMENT MODE"
           pure 'True
   )
