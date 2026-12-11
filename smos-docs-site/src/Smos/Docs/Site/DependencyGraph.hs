{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Smos.Docs.Site.DependencyGraph where

import Data.ByteString (ByteString)
import Data.FileEmbed
import Language.Haskell.TH
import Language.Haskell.TH.Syntax
import System.Environment

dependencyGraph :: Maybe ByteString
dependencyGraph =
  $$( Code $ do
        -- [allow:HsOptEnvConfOnly] The build environment sets this, and Template Haskell reads it at compile time, before any settings parser could run.
        md <- runIO $ lookupEnv "SMOS_DOCS_DEPENDENCY_GRAPH"
        case md of
          Nothing -> do
            runIO $ putStrLn "WARNING: Building without dependency graph, set SMOS_DOCS_DEPENDENCY_GRAPH to build them during development."
            examineCode [||Nothing||]
          Just fp -> do
            runIO $ putStrLn $ concat ["Building with dependency graph at ", fp]
            unsafeTExpCoerce (embedFileIfExists fp)
    )
