{-# LANGUAGE QuasiQuotes #-}

module Smos.Archive.Commands.FileSpec (spec) where

import Data.Time
import Path
import Smos.Archive.Commands.File
import Smos.Data
import Smos.Data.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "prepareToArchive" $ do
    it "produces valid smos files" $ producesValid2 prepareToArchive
  describe "destinationFile" $ do
    it "outputs the same as last time" $ do
      goldenStringFile "test_resources/destination.txt" $
        fromAbsFile
          <$> destinationFile
            (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 07 20 20))
            [absdir|/home/user/workflow|]
            [absdir|/home/user/archive|]
            [absfile|/home/user/workflow/file/to/archive.smos|]
    it "keeps the name of a file that starts with a dot" $ do
      af <-
        destinationFile
          (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 07 20 20))
          [absdir|/home/user/workflow|]
          [absdir|/home/user/archive|]
          [absfile|/home/user/workflow/projects/.secret.smos|]
      af `shouldBe` [absfile|/home/user/archive/projects/.secret_2021-04-23_072020.smos|]
    it "keeps the dot of a name that ends in a dot" $ do
      af <-
        destinationFile
          (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 07 20 20))
          [absdir|/home/user/workflow|]
          [absdir|/home/user/archive|]
          [absfile|/home/user/workflow/projects/notes..smos|]
      af `shouldBe` [absfile|/home/user/archive/projects/notes._2021-04-23_072020.smos|]

  describe "parseArchiveFileTimestamp" $ do
    it "parses the timestamp of an archived file that starts with a dot" $
      parseArchiveFileTimestamp [absfile|/home/user/archive/projects/.secret_2021-04-23_072020.smos|]
        `shouldBe` Just (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 07 20 20))
    it "parses the timestamp of an archived file whose name ended in a dot" $
      parseArchiveFileTimestamp [absfile|/home/user/archive/projects/notes._2021-04-23_072020.smos|]
        `shouldBe` Just (LocalTime (fromGregorian 2021 04 23) (TimeOfDay 07 20 20))
    it "can parse a timestamp from a destinationFile" $
      forAllValid $ \lt -> do
        af <-
          destinationFile
            lt
            [absdir|/home/user/workflow|]
            [absdir|/home/user/archive|]
            [absfile|/home/user/workflow/file/to/archive.smos|]
        parseArchiveFileTimestamp af `shouldBe` Just (mkImpreciseLocalTime lt)
