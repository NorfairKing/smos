module Smos.OptParse.BareSpec (spec) where

import OptEnvConf.Test
import Smos.OptParse.Bare
import Test.Syd

spec :: Spec
spec =
  describe "bareInstructionsParser" $
    it "reads the editor from EDITOR" $
      parserEnvTest
        bareInstructionsParser
        [("EDITOR", "foo")]
        BareInstructions
          { bareInstructionsStartingPath = Nothing,
            bareInstructionsEditor = Just "foo"
          }
