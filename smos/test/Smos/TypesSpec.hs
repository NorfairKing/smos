module Smos.TypesSpec (spec) where

import Data.List
import Smos.Default
import Smos.Types
import Test.Syd

spec :: Spec
spec =
  describe "KeyMap" $ do
    let actionNames = sort . map anyActionName . keyMapActions
    it "keeps the actions of both key maps when combining them" $
      actionNames (defaultKeyMap <> defaultKeyMap)
        `shouldBe` sort (concatMap actionNames [defaultKeyMap, defaultKeyMap])
