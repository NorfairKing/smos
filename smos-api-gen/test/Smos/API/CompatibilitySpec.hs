{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Smos.API.CompatibilitySpec
  ( spec,
  )
where

import Data.Aeson as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import qualified Data.DirForest as DF
import qualified Data.Map as M
import Data.Mergeful as Mergeful
import Data.SemVer as Version
import qualified Data.Set as S
import Data.Time
import qualified Data.UUID as UUID
import qualified Data.UUID.Typed as Typed
import Path
import Smos.API
import Smos.API.Gen ()
import Smos.Data
import Smos.Report.Agenda
import Smos.Report.Next
import Test.Syd
import Test.Syd.Aeson
import Test.Syd.Validity

spec :: Spec
spec = do
  let outputGoldenTest :: (Show a, Eq a, ToJSON a, FromJSON a) => Path Rel Dir -> a -> Spec
      outputGoldenTest d val =
        it "outputs the version the same way as before" $
          pureGoldenJSONValueFile (fromRelFile ([reldir|test_resources|] </> d </> [relfile|output.json|])) val
  let inputGoldenTest :: forall a. (Validity a, Show a, FromJSON a, ToJSON a) => Path Rel Dir -> a -> Spec
      inputGoldenTest d current = do
        let inputDir = [reldir|test_resources|] </> d </> [reldir|input|]
        it "input" $
          pureGoldenJSONFile (concat [fromRelDir inputDir, "v", Version.toString apiVersion, ".json"]) (toJSON current)
        scenarioDir inputDir $ \rf ->
          it "can still parse the old input" $ do
            bs <- SB.readFile (fromRelFile (inputDir </> rf))
            case JSON.eitherDecode (LB.fromStrict bs) of
              Left err -> expectationFailure err
              Right r -> shouldBeValid (r :: a)
  describe "GetAPIVersion" $
    outputGoldenTest [reldir|api-version|] apiVersion
  describe "PostRegister" $
    describe "can still parse old Register inputs" $
      inputGoldenTest [reldir|register|] $
        Register
          { registerUsername = Username "user",
            registerPassword = "password"
          }
  describe "PostLogin" $
    describe "can still parse old Login inputs" $
      inputGoldenTest [reldir|login|] $
        Login
          { loginUsername = Username "user",
            loginPassword = "password"
          }
  describe "PostSync" $
    describe "can still parse old Login inputs" $ do
      inputGoldenTest [reldir|sync|] $
        Smos.API.SyncRequest
          { syncRequestItems =
              Mergeful.SyncRequest
                { syncRequestNewItems =
                    M.fromList
                      [ ([relfile|example.smos|], SyncFile {syncFileContents = "contents"})
                      ],
                  syncRequestKnownItems =
                    M.fromList
                      [ ([relfile|example2.smos|], initialServerTime)
                      ],
                  syncRequestKnownButChangedItems =
                    M.fromList
                      [ ( [relfile|example3.smos|],
                          Mergeful.Timed (SyncFile {syncFileContents = "contents3"}) initialServerTime
                        )
                      ],
                  syncRequestDeletedItems =
                    M.fromList
                      [ ([relfile|example4.smos|], initialServerTime)
                      ]
                }
          }
      outputGoldenTest [reldir|sync|] $
        Mergeful.SyncResponse
          { syncResponseClientAdded =
              M.fromList
                [ ( [relfile|example5.smos|] :: Path Rel File,
                    ClientAddition
                      { clientAdditionId = [relfile|example5.smos|] :: Path Rel File,
                        clientAdditionServerTime = initialServerTime
                      }
                  )
                ],
            syncResponseClientChanged =
              M.fromList
                [ ([relfile|example6.smos|], initialServerTime)
                ],
            syncResponseClientDeleted = S.singleton [relfile|example7.smos|],
            syncResponseServerAdded =
              M.fromList
                [ ( [relfile|example8.smos|],
                    Mergeful.Timed (SyncFile {syncFileContents = "contents8"}) initialServerTime
                  )
                ],
            syncResponseServerChanged =
              M.fromList
                [ ( [relfile|example9.smos|],
                    Mergeful.Timed (SyncFile {syncFileContents = "contents9"}) initialServerTime
                  )
                ],
            syncResponseServerDeleted = S.singleton [relfile|example10.smos|],
            syncResponseConflicts =
              M.fromList
                [ ( [relfile|example11.smos|],
                    Mergeful.Timed (SyncFile {syncFileContents = "contents11"}) initialServerTime
                  )
                ],
            syncResponseConflictsClientDeleted =
              M.fromList
                [ ( [relfile|example12.smos|],
                    Mergeful.Timed (SyncFile {syncFileContents = "contents12"}) initialServerTime
                  )
                ],
            syncResponseConflictsServerDeleted = S.singleton [relfile|example13.smos|]
          }
  let smosFileExample = SmosFile [Node (newEntry "hello") []]
  describe "GetListSmosFiles" $ outputGoldenTest [reldir|files|] $ DF.singletonFile [relfile|example14.smos|] smosFileExample
  describe "GetSmosFile" $ outputGoldenTest [reldir|file-get|] smosFileExample
  describe "PutSmosFile" $ inputGoldenTest [reldir|file-put|] smosFileExample
  describe "GetNextActionReport" $
    outputGoldenTest [reldir|report/next|] $
      NextActionReport
        { nextActionReportEntries =
            [ NextActionEntry
                { nextActionEntryTodoState = Nothing,
                  nextActionEntryHeader = "hello",
                  nextActionEntryFilePath = [relfile|example14.smos|]
                }
            ]
        }
  describe "GetAgendaReport" $
    outputGoldenTest [reldir|report/agenda|] $
      AgendaReport
        { agendaReportPast = [],
          agendaReportPresent =
            AgendaTodayReport
              { agendaTodayReportEntries =
                  []
              },
          agendaReportFuture = []
        }
  describe "GetListBackups" $
    outputGoldenTest
      [reldir|backups|]
      [ BackupInfo
          { backupInfoUUID = Typed.UUID (UUID.fromWords 0 1 2 3),
            backupInfoTime = UTCTime (fromGregorian 2021 04 16) 8765,
            backupInfoSize = 543
          }
      ]
  describe "GetBackup" $ do
    inputGoldenTest [reldir|backup-get|] $ Typed.UUID (UUID.fromWords 1 2 3 4)
  describe "PostBackup" $ do
    outputGoldenTest [reldir|backup-post|] $ Typed.UUID (UUID.fromWords 2 3 4 5)
