{-# LANGUAGE OverloadedStrings #-}

module Smos.Actions.UtilsSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Smos.Actions.Utils
import Test.Syd

spec :: Spec
spec =
  describe "applyMaybeDeleteOrUpdate" $ do
    it "keeps the other tags when unsetting a tag that is not there" $
      applyMaybeDeleteOrUpdate
        (>>= tagsCursorUnsetTag "work")
        (Just (makeTagsCursor ("home" :| [])))
        `shouldBe` Just (makeTagsCursor ("home" :| []))
    it "removes the tag when unsetting a tag that is there" $
      applyMaybeDeleteOrUpdate
        (>>= tagsCursorUnsetTag "work")
        (Just (makeTagsCursor ("home" :| ["work"])))
        `shouldBe` Just (makeTagsCursor ("home" :| []))
    it "removes the tags when unsetting the only tag" $
      applyMaybeDeleteOrUpdate
        (>>= tagsCursorUnsetTag "work")
        (Just (makeTagsCursor ("work" :| [])))
        `shouldBe` Nothing
