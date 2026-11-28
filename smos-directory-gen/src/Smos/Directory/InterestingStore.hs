{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Directory.InterestingStore where

import Control.Monad.IO.Class
import Data.ByteString (ByteString)
import qualified Data.ByteString as SB
import Data.DirForest (DirForest (..), DirTree (..))
import qualified Data.DirForest as DF
import Data.Either
import Data.GenValidity
import Data.GenValidity.ByteString ()
import Data.GenValidity.DirForest
import Data.GenValidity.Path ()
import qualified Data.Map as M
import Data.Maybe
import GHC.Generics (Generic)
import Path
import Smos.Data
import Smos.Data.Gen

data InterestingStore = InterestingStore
  { interestingStoreWorkflowFiles :: !(DirForest SmosFile),
    interestingStoreProjectFiles :: !(DirForest SmosFile),
    interestingStoreArchiveFiles :: !(DirForest SmosFile),
    interestingStoreArchivedProjectFiles :: !(DirForest SmosFile),
    interestingStoreOtherFiles :: !(DirForest ByteString)
  }
  deriving (Show, Eq, Generic)

instance GenValid InterestingStore where
  genValid = do
    interestingStoreWorkflowFiles <- genDirForestOf genInterestingSmosFile
    interestingStoreProjectFiles <- genDirForestOf genInterestingSmosFile
    interestingStoreArchiveFiles <- genDirForestOf genInterestingSmosFile
    interestingStoreArchivedProjectFiles <- genDirForestOf genInterestingSmosFile
    interestingStoreOtherFiles <- genValid
    pure $ InterestingStore {..}
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance Validity InterestingStore where
  validate is =
    mconcat
      [ genericValidate is,
        declare "The files all fit in one dirforest without insertion errors" $ isRight $ interestingStoreSafeSmosFileDF is
      ]

emptyInterestingStore :: InterestingStore
emptyInterestingStore =
  InterestingStore
    { interestingStoreWorkflowFiles = DF.empty,
      interestingStoreProjectFiles = DF.empty,
      interestingStoreArchiveFiles = DF.empty,
      interestingStoreArchivedProjectFiles = DF.empty,
      interestingStoreOtherFiles = DF.empty
    }

writeInterestingStore :: (MonadIO m) => Path Abs Dir -> InterestingStore -> m ()
writeInterestingStore dir is@InterestingStore {..} = do
  let writeSBF :: Path Abs File -> ByteString -> IO ()
      writeSBF p c = SB.writeFile (fromAbsFile p) c
  let writeSF :: Path Abs File -> SmosFile -> IO ()
      writeSF p c = writeSBF (fromMaybe p $ replaceExtension ".smos" p) (smosFileYamlBS c)
  let smosFileDf = interestingStoreSmosFileDF is
  liftIO $ DF.write dir smosFileDf writeSF
  liftIO $ DF.write dir interestingStoreOtherFiles writeSBF

interestingStoreSmosFileDF :: InterestingStore -> DirForest SmosFile
interestingStoreSmosFileDF = fromRight (error "Cannot happen for valid interesting stores") . interestingStoreSafeSmosFileDF

interestingStoreSafeSmosFileDF :: InterestingStore -> Either (DF.InsertionError SmosFile) (DirForest SmosFile)
interestingStoreSafeSmosFileDF InterestingStore {..} =
  DF.unions
    [ DirForest $ M.singleton "projects" $ NodeDir interestingStoreProjectFiles,
      DirForest $ M.singleton "archive" $ NodeDir interestingStoreArchiveFiles,
      DirForest $ M.singleton "archive" $ NodeDir $ DirForest $ M.singleton "projects" $ NodeDir interestingStoreArchivedProjectFiles,
      interestingStoreWorkflowFiles
    ]
