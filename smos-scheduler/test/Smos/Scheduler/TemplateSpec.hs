{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.Scheduler.TemplateSpec (spec) where

import Data.GenValidity.Text ()
import Smos.Scheduler.Template
import Smos.Scheduler.Template.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @TemplatePiece
  genValidSpec @Template
  describe "normaliseTemplate" $ it "produces valid templates" $ producesValid normaliseTemplate
  describe "renderTimeTemplatePiece" $ it "produces valids values" $ producesValid renderTimeTemplatePiece
  describe "renderTimeTemplate" $ it "produces valids values" $ producesValid renderTimeTemplate
  describe "renderTimeTemplate and parseTimeTemplate" $ it "are inverses" $ forAllValid $ \t -> parseTimeTemplate (renderTimeTemplate t) `shouldBe` Right t
  describe "parseTemplate" $ do
    it "parses into valid values" $ producesValid parseTimeTemplate
    let s t ps =
          let r = Template ps
           in it (concat ["succesfully parses ", show t, " into ", show r]) $ parseTimeTemplate t `shouldBe` Right r
    let f t = it (concat ["correctly fails to parse ", show t]) $ case parseTimeTemplate t of
          Left _ -> pure ()
          Right r -> expectationFailure $ concat ["Should have failed to parse, but succeeded and parsed ", show r]
    -- Literal
    s "" []
    s "hello" [TemplatePieceLit "hello"]
    s "hello world" [TemplatePieceLit "hello world"]
    -- Time
    s "[]" [TemplatePieceTime ""]
    s "hello[world]" [TemplatePieceLit "hello", TemplatePieceTime "world"]
    s "hello[ world ]" [TemplatePieceLit "hello", TemplatePieceTime "world"]
    f "hello["
    f "hello[world"
    f "hello[ world"
    -- Relative Time
    s "[|]" [TemplatePieceRelTime "" ""]
    s "foo[bar|quux]" [TemplatePieceLit "foo", TemplatePieceRelTime "bar" "quux"]
    s "foo[ bar | quux ]" [TemplatePieceLit "foo", TemplatePieceRelTime "bar" "quux"]
