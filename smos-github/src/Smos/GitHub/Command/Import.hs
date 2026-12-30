{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.GitHub.Command.Import where

import Control.Monad
import Data.Aeson
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import GitHub (github)
import qualified GitHub
import Path
import Smos.Data
import Smos.Directory.Resolution
import Smos.GitHub.Issue
import Smos.GitHub.OptParse
import System.Exit

githubImport :: Settings -> ImportSettings -> IO ()
githubImport Settings {..} ImportSettings {..} = do
  case settingsGitHubOauthToken of
    Nothing -> putStrLn "WARNING: No OAUTH token configured. Some functionality may not work without it."
    Just _ -> pure ()
  case parseGitHubUrl importSettingsUrl of
    Nothing -> die $ concat ["Could not parse as a URL of a github issue or pull request:", importSettingsUrl]
    Just gitHubUrl -> do
      projectsDir <- resolveDirProjectsDir settingsDirectorySettings
      let mAuth = GitHub.OAuth . TE.encodeUtf8 <$> settingsGitHubOauthToken
      mDetails <- forM mAuth $ \auth ->
        fetchDetails auth gitHubUrl
      now <- getCurrentTime
      case (,)
        <$> resolveProjectPath projectsDir gitHubUrl importSettingsDestination
        <*> renderSmosProject now importSettingsUrl gitHubUrl mDetails of
        -- Neither the path nor the project says why it could not be made, so this message cannot either.
        -- Have them return the reason to show it here.
        Nothing -> die "Failed to render this issue/pr as a smos project."
        Just (path, smosFile) -> do
          putStrLn $ unwords ["Importing to", fromAbsFile path]
          if importSettingsForce
            then writeSmosFile path smosFile
            else do
              result <- writeNewSmosFile path smosFile
              case result of
                NewFileResultAlreadyExists -> die $ concat ["File already exists, not overwriting: ", show @(Path Abs File) path]
                NewFileResultWritten -> pure ()

resolveProjectPath :: Path Abs Dir -> GitHubUrl -> ImportDestination -> Maybe (Path Abs File)
resolveProjectPath projectsDir gitHubUrl ImportDestination {..} = do
  let dir = case importDestinationDirectory of
        Nothing -> projectsDir
        Just someBase -> case someBase of
          Path.Abs ad -> ad
          Path.Rel rd -> projectsDir </> rd

  case importDestinationFile of
    Nothing -> case renderProjectPath gitHubUrl of
      Nothing -> Nothing
      Just rf -> pure $ dir </> rf
    Just someBase -> pure $ case someBase of
      Path.Abs af -> af
      Path.Rel rf -> dir </> rf

renderProjectPath :: GitHubUrl -> Maybe (Path Rel File)
renderProjectPath gitHubUrl = do
  let filePath = case gitHubUrl of
        GitHubUrlIssue _ repoName issueNumber ->
          mconcat
            [ T.unpack (GitHub.untagName repoName),
              "/issue-",
              show @Int $ GitHub.unIssueNumber issueNumber,
              ".smos"
            ]
        GitHubUrlPullRequest _ repoName pullRequestNumber ->
          mconcat
            [ T.unpack (GitHub.untagName repoName),
              "/pr-",
              show @Int $ GitHub.unIssueNumber pullRequestNumber,
              ".smos"
            ]
  parseRelFile filePath

renderSmosProject :: UTCTime -> String -> GitHubUrl -> Maybe ImportDetails -> Maybe SmosFile
renderSmosProject now urlString gitHubUrl mDetails = do
  let ownerNameText = GitHub.untagName $ case gitHubUrl of
        GitHubUrlIssue ownerName _ _ -> ownerName
        GitHubUrlPullRequest ownerName _ _ -> ownerName
  let repoNameText = GitHub.untagName $ case gitHubUrl of
        GitHubUrlIssue _ repoName _ -> repoName
        GitHubUrlPullRequest _ repoName _ -> repoName
  let titleText = case gitHubUrl of
        GitHubUrlIssue _ _ issueNumber ->
          let issueNumberText = T.pack $ show @Int $ GitHub.unIssueNumber issueNumber
           in mconcat
                [ repoNameText,
                  " issue ",
                  issueNumberText
                ]
        GitHubUrlPullRequest _ _ pullRequestNumber ->
          let pullRequestNumberText = T.pack $ show @Int $ GitHub.unIssueNumber pullRequestNumber
           in mconcat
                [ repoNameText,
                  " pull request ",
                  pullRequestNumberText
                ]
  title <- header titleText
  urlProperty <- propertyValue $ T.pack urlString
  goalProperty <-
    propertyValue $
      T.unwords
        [ "Resolve",
          titleText
        ]
  ownerProperty <- propertyValue ownerNameText
  repoProperty <- propertyValue repoNameText
  detailProperties <- case mDetails of
    Nothing -> pure M.empty
    Just ImportDetails {..} -> do
      titleProperty <- propertyValue importDetailsTitle
      pure $ M.singleton "title" titleProperty
  let properties =
        mconcat
          [ M.fromList
              [ ("url", urlProperty),
                ("goal", goalProperty),
                ("owner", ownerProperty),
                ("repo", repoProperty)
              ],
            detailProperties
          ]
  titleEntry <-
    entrySetState
      now
      (Just "TODO")
      ((newEntry title) {entryProperties = properties})
  pure $
    SmosFile
      [ Node
          titleEntry
          []
      ]

data ImportDetails = ImportDetails
  { importDetailsTitle :: !Text
  }
  deriving (Show, Generic)

instance Validity ImportDetails

fetchDetails :: GitHub.Auth -> GitHubUrl -> IO ImportDetails
fetchDetails auth gitHubUrl = do
  let errOrGitHub :: (FromJSON result) => GitHub.Request rw result -> IO result
      errOrGitHub request = do
        errOrResult <- github auth request
        case errOrResult of
          Left err -> die $ show @GitHub.Error err
          Right result -> pure result
  case gitHubUrl of
    GitHubUrlPullRequest o r i -> do
      GitHub.PullRequest {..} <- errOrGitHub $ GitHub.pullRequestR o r i
      let importDetailsTitle = pullRequestTitle
      pure ImportDetails {..}
    GitHubUrlIssue o r i -> do
      GitHub.Issue {..} <- errOrGitHub $ GitHub.issueR o r i
      let importDetailsTitle = issueTitle
      pure ImportDetails {..}
