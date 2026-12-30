{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.GitHub.Command.List (githubList) where

import Conduit
import Control.Concurrent.Async
import Control.Monad
import Data.Aeson
import qualified Data.Conduit.Combinators as C
import Data.List
import qualified Data.Map as M
import Data.Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import GitHub (IssueNumber (..), github, unIssueNumber)
import qualified GitHub
import GitHub.Auth (Auth (OAuth))
import GitHub.Data.Name
import Path
import Smos.CLI.Colour
import Smos.CLI.Formatting
import Smos.Data
import Smos.Directory.Archive
import Smos.Directory.Resolution
import Smos.Directory.ShouldPrint
import Smos.Directory.Streaming
import Smos.GitHub.Issue
import Smos.GitHub.OptParse
import System.IO
import Text.Colour
import Text.Colour.Term

githubList :: Settings -> IO ()
githubList Settings {..} = do
  wd <- resolveDirWorkflowDir settingsDirectorySettings
  case settingsGitHubOauthToken of
    Nothing -> putStrLn "WARNING: No OAUTH token configured. Some functionality may not work without it."
    Just _ -> pure ()
  trips <-
    runConduit $
      streamSmosFilesFromWorkflowRel HideArchive settingsDirectorySettings
        .| parseSmosFilesRel wd
        .| printShouldPrint (ShouldPrintWarning stderr)
        .| smosFileEntries
        .| C.concatMap (\(rf, e) -> (,,) rf e <$> parseEntryGitHubUrl e) -- C.concatMap generalises mapMaybe
        .| sinkList
  let mAuth = OAuth . TE.encodeUtf8 <$> settingsGitHubOauthToken
  report <- completeListReport mAuth trips
  putChunksLocale $ renderGitHubListReport settingsColourSettings report

parseEntryGitHubUrl :: Entry -> Maybe GitHubUrl
parseEntryGitHubUrl e = do
  guard (not (entryIsDone e))
  up <- M.lookup "url" $ entryProperties e
  parseGitHubUrl (T.unpack (unPropertyValue up))

newtype GitHubListReport = GitHubListReport {unGitHubListReport :: [ListReportRow]}

completeListReport :: Maybe GitHub.Auth -> [(Path Rel File, Entry, GitHubUrl)] -> IO GitHubListReport
completeListReport mAuth = fmap (GitHubListReport . sortOn listReportRowBall) . mapConcurrently (fillInRow mAuth)

renderGitHubListReport :: ColourSettings -> GitHubListReport -> [Chunk]
renderGitHubListReport colourSettings GitHubListReport {..} =
  formatAsBicolourTable colourSettings $
    headerRow : map renderListReportRow unGitHubListReport

headerRow :: [Chunk]
headerRow =
  map underline ["file", "state", "header", "owner", "repo", "number", "state", "update"]

data ListReportRow = ListReportRow
  { listReportRowPath :: !(Path Rel File),
    listReportRowEntry :: !Entry,
    listReportRowGitHubUrl :: !GitHubUrl,
    listReportRowState :: !(Maybe GitHub.IssueState),
    listReportRowMerged :: !(Maybe UTCTime),
    listReportRowBall :: !(Maybe Ball)
  }

-- Note: The order of the constructors matters for the ordering of the list
data Ball = BallInOurCourt | BallInTheirCourt
  deriving (Eq, Ord)

fillInRow :: Maybe GitHub.Auth -> (Path Rel File, Entry, GitHubUrl) -> IO ListReportRow
fillInRow mAuth (listReportRowPath, listReportRowEntry, listReportRowGitHubUrl) = do
  let mGitHub :: (FromJSON result) => GitHub.Request rw result -> IO (Maybe result)
      mGitHub req = case mAuth of
        Nothing -> pure Nothing
        Just auth -> do
          errOrRes <- github auth req
          pure $ case errOrRes of
            -- A failed request leaves the row without what GitHub would have said, rather than stopping the whole list.
            -- The error itself is dropped; show it in the row if that gap turns out to mislead.
            Left _ -> Nothing
            Right r -> Just r
  (listReportRowState, listReportRowMerged, mRemoteLastUpdate) <- case listReportRowGitHubUrl of
    GitHubUrlPullRequest o r i -> do
      pr <- mGitHub $ GitHub.pullRequestR o r i
      pure
        ( GitHub.pullRequestState <$> pr,
          pr >>= GitHub.pullRequestMergedAt,
          GitHub.pullRequestUpdatedAt <$> pr
        )
    GitHubUrlIssue o r i -> do
      iss <- mGitHub $ GitHub.issueR o r i
      pure
        ( GitHub.issueState <$> iss,
          Nothing,
          GitHub.issueUpdatedAt <$> iss
        )
  let listReportRowBall = do
        elu <- entryLastUpdate listReportRowEntry
        rlu <- mRemoteLastUpdate
        let dependingOnTime = if rlu >= elu then BallInOurCourt else BallInTheirCourt
        pure $ case entryState listReportRowEntry of
          Just "WAITING" -> dependingOnTime
          _ -> BallInOurCourt
  pure ListReportRow {..}

entryLastUpdate :: Entry -> Maybe UTCTime
entryLastUpdate = fmap stateHistoryEntryTimestamp . listToMaybe . unStateHistory . entryStateHistory

renderListReportRow :: ListReportRow -> [Chunk]
renderListReportRow ListReportRow {..} =
  concat
    [ [ pathChunk listReportRowPath,
        mTodoStateChunk $ entryState listReportRowEntry,
        headerChunk $ entryHeader listReportRowEntry
      ],
      githubUrlChunks listReportRowGitHubUrl,
      [ case listReportRowMerged of
          Nothing -> maybe "" stateChunk listReportRowState
          Just _ -> "merged",
        maybe "" ballChunk listReportRowBall
      ]
    ]

githubUrlChunks :: GitHubUrl -> [Chunk]
githubUrlChunks = \case
  GitHubUrlPullRequest n r i -> [nameChunk n, nameChunk r, issueNumberChunk i]
  GitHubUrlIssue n r i -> [nameChunk n, nameChunk r, issueNumberChunk i]

nameChunk :: Name a -> Chunk
nameChunk = chunk . untagName

issueNumberChunk :: IssueNumber -> Chunk
issueNumberChunk = chunk . T.pack . show @Int . unIssueNumber

stateChunk :: GitHub.IssueState -> Chunk
stateChunk =
  chunk . \case
    GitHub.StateOpen -> "open"
    GitHub.StateClosed -> "closed"

ballChunk :: Ball -> Chunk
ballChunk = \case
  BallInOurCourt -> fore yellow "ready"
  BallInTheirCourt -> fore blue "waiting"
