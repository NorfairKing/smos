{-# LANGUAGE QuasiQuotes #-}

module Smos.Data.NewFileSpec (spec) where

import qualified Data.ByteString as SB
import Data.GenValidity.ByteString ()
import Path
import Path.IO
import Smos.Data.NewFile
import System.Exit
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "writeNewFileWith" $ do
    it "writes a file in a directory that does not exist yet" $
      forAllValid $ \contents ->
        withSystemTempDir "smos-data-test" $ \tdir -> do
          let path = tdir </> [relfile|directory/new.smos|]
          writeNewFileWith (\p -> SB.writeFile (fromAbsFile p) contents) path `shouldReturn` NewFileResultWritten
          SB.readFile (fromAbsFile path) `shouldReturn` contents

    it "leaves an existing file as it was" $
      forAllValid $ \oldContents ->
        forAllValid $ \newContents ->
          withSystemTempDir "smos-data-test" $ \tdir -> do
            let path = tdir </> [relfile|existing.smos|]
            SB.writeFile (fromAbsFile path) oldContents
            writeNewFileWith (\p -> SB.writeFile (fromAbsFile p) newContents) path `shouldReturn` NewFileResultAlreadyExists
            SB.readFile (fromAbsFile path) `shouldReturn` oldContents

    it "leaves nothing behind when writing fails" $
      withSystemTempDir "smos-data-test" $ \tdir -> do
        let path = tdir </> [relfile|failed.smos|]
        writeNewFileWith (\_ -> exitWith (ExitFailure 1)) path `shouldThrow` (== ExitFailure 1)
        forgivingAbsence (SB.readFile (fromAbsFile path)) `shouldReturn` Nothing
