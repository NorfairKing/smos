{-# OPTIONS_GHC -fno-warn-orphans #-}

module Smos.GitHub.Issue.Gen where

import Data.GenValidity
import Data.GenValidity.Text ()
import GitHub
import Smos.GitHub.Issue

instance GenValid GitHubUrl where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid IssueNumber where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid (Name a) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
