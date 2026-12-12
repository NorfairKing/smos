{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Smos.OptParseSpec (spec) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import OptEnvConf.Test
import Smos.OptParse
import Test.Syd

spec :: Spec
spec = do
  describe "parseSettings" $ do
    let modes = fmap (\settings -> (settingsExplainerMode settings, settingSandboxMode settings)) parseSettings
    it "turns on only explainer mode with --explainer-mode" $
      parserArgsTest modes ["--explainer-mode"] (Just True, Just False)
    it "turns on only explainer mode with EXPLAINER_MODE" $
      parserEnvTest modes [("EXPLAINER_MODE", "")] (Just True, Just False)
    it "turns on only sandbox mode with --sandbox-mode" $
      parserArgsTest modes ["--sandbox-mode"] (Just False, Just True)
    it "turns on only sandbox mode with SANDBOX_MODE" $
      parserEnvTest modes [("SANDBOX_MODE", "")] (Just False, Just True)
    it "turns on only sandbox mode with sandbox-mode in the configuration" $
      parserConfTest modes (KeyMap.fromList [("sandbox-mode", JSON.Bool True)]) (Just False, Just True)
  settingsLintSpec @Instructions
  goldenSettingsReferenceDocumentationSpec @Instructions "documentation.txt" "smos"
  goldenSettingsNixOptionTypeSpec @Instructions "options.nix"
