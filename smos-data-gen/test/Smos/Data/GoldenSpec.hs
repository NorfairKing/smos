{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Smos.Data.GoldenSpec (spec) where

import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map as M
import Data.SemVer as Version
import qualified Data.Set as S
import Data.Time
import Path
import Smos.Data
import Test.Syd

spec :: Spec
spec = do
  let goldenFormatsSpec ::
        String ->
        Path Rel File ->
        SmosFile ->
        Spec
      goldenFormatsSpec name f sf = do
        let formats = [".smos", ".yaml", ".json", ".pretty-json"]
        let encodeAs = \case
              ".smos" -> smosFileYamlBS
              ".yaml" -> smosFileYamlBS
              ".json" -> LB.toStrict . smosFileJSONBS
              ".pretty-json" -> LB.toStrict . smosFileJSONPrettyBS
              s -> error $ concat ["unknown format:", s]
        forM_ formats $ \format ->
          it (unwords ["outputs the", show name, "as", format, "the same as before"]) $ do
            versionDir <- parseRelDir (concat ["v", Version.toString currentDataVersion])
            fileWithFormat <- addExtension format f
            let goldenFile = [reldir|test_resources/compatibility|] </> versionDir </> fileWithFormat
            pure (pureGoldenByteStringFile (fromRelFile goldenFile) (encodeAs format sf)) :: IO (GoldenTest ByteString)
  goldenFormatsSpec "Empty" [relfile|empty|] emptySmosFile
  goldenFormatsSpec
    "Single simple entry"
    [relfile|single-simple-entry|]
    ( makeSmosFile
        [ Node
            (newEntry "hello world")
            []
        ]
    )
  goldenFormatsSpec
    "Single complex entry"
    [relfile|single-complex-entry|]
    ( makeSmosFile
        [ Node
            ( (newEntry "hello world")
                { entryContents = Just "some\nbig\ncontents",
                  entryTimestamps =
                    M.fromList
                      [ ("SCHEDULED", TimestampDay (fromGregorian 2021 03 12)),
                        ("DEADLINE", TimestampDay (fromGregorian 2021 03 13))
                      ],
                  entryProperties =
                    M.fromList
                      [ ("timewindow", "30m"),
                        ("client", "cssyd")
                      ],
                  entryTags = S.fromList ["online", "home"]
                }
            )
            []
        ]
    )
  goldenFormatsSpec
    "Single simple Tree"
    [relfile|single-simple-Tree|]
    ( makeSmosFile
        [ Node
            (newEntry "foo")
            [ Node (newEntry "bar") [],
              Node (newEntry "quux") []
            ]
        ]
    )
  goldenFormatsSpec
    "State history entry"
    [relfile|state-history-entry|]
    ( makeSmosFile
        [ Node
            ( (newEntry "started")
                { entryStateHistory =
                    StateHistory
                      [ StateHistoryEntry
                          { stateHistoryEntryNewState = Just "STARTED",
                            stateHistoryEntryTimestamp = UTCTime (fromGregorian 2022 01 22) 1234
                          }
                      ]
                }
            )
            []
        ]
    )
  goldenFormatsSpec
    "Logbook entry"
    [relfile|logbook-entry|]
    ( makeSmosFile
        [ Node
            ( (newEntry "clocked in")
                { entryLogbook = LogbookOpen (UTCTime (fromGregorian 2022 01 22) 1234) []
                }
            )
            [],
          Node
            ( (newEntry "clocked out")
                { entryLogbook =
                    LogbookClosed
                      [ LogbookEntry
                          { logbookEntryStart = UTCTime (fromGregorian 2022 01 22) 1234,
                            logbookEntryEnd = UTCTime (fromGregorian 2022 01 22) 1234
                          }
                      ]
                }
            )
            []
        ]
    )
