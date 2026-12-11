{-# LANGUAGE TemplateHaskell #-}

module Smos.Docs.Site.Constants where

import Language.Haskell.TH
import Language.Haskell.TH.Load
import System.Environment

development :: Bool
development =
  $( do
       -- [allow:HsOptEnvConfOnly] The build environment sets this, and Template Haskell reads it at compile time, before any settings parser could run.
       md <- runIO $ lookupEnv "DEVELOPMENT"
       pure $
         ConE $
           case md of
             Nothing -> 'False
             Just _ -> 'True
   )

mode :: Mode
mode = if development then LoadLive else BakeIn
