{-# LANGUAGE NumericUnderscores #-}

module Smos.LaunchSpec (spec) where

import Data.GenValidity.Path ()
import Path
import Path.IO
import Smos
import Smos.Data
import Smos.Data.Gen ()
import Smos.Default
import Smos.Directory.OptParse
import Smos.Instance
import Smos.Terminal
import Smos.Types
import System.Environment
import Test.Syd
import Test.Syd.Validity
import UnliftIO
import UnliftIO.Concurrent

spec :: Spec
spec = do
  let startupSpec :: WorkflowDirSpec -> Path Abs File -> IO ()
      startupSpec workflowDirSpec startupFile = do
        let config =
              defaultConfig
                { smosConfigReportSettings =
                    defaultReportSettings
                      { reportSettingsDirectorySettings =
                          defaultDirectorySettings
                            { directorySettingsConfigWorkflowFileSpec = workflowDirSpec
                            }
                      }
                }
        withSmosInstance config (Just $ StartingPathFile startupFile) $ \smosHandle -> do
          threadDelay 100_000 -- Wait a bit to be sure that smos did the initialisation
          let smosAsync = terminalHandleAsync smosHandle
          link smosAsync
          mErrOrDone <- poll smosAsync
          case mErrOrDone of
            Just (Left err) -> liftIO $ expectationFailure $ displayException err
            Just (Right ()) -> liftIO $ expectationFailure "Smos exited."
            Nothing -> cancel smosAsync
  modifyMaxSuccess (`div` 50) . sequential $ do
    describe "Launching smos with" $ do
      describe "a specified" $ do
        describe "nonexistent workflow dir" $ do
          specify "on a nonexistent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \rf ->
                withSystemTempDir "smos-test" $ \td -> do
                  let wd = td </> rd
                  let file = td </> rf
                  startupSpec (WorkflowDirSpecAbsolute wd) file
          specify "on an existent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \rf ->
                forAllValid $ \sf ->
                  withSystemTempDir "smos-test" $ \td -> do
                    let wd = td </> rd
                    let file = td </> rf
                    writeSmosFile file sf
                    startupSpec (WorkflowDirSpecAbsolute wd) file
        describe "existent workflow dir" $ do
          specify "on a nonexistent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \rf ->
                withSystemTempDir "smos-test" $ \td -> do
                  let wd = td </> rd
                  ensureDir wd
                  let file = td </> rf
                  startupSpec (WorkflowDirSpecAbsolute wd) file
          specify "on an existent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \rf ->
                forAllValid $ \sf ->
                  withSystemTempDir "smos-test" $ \td -> do
                    let wd = td </> rd
                    ensureDir wd
                    let file = td </> rf
                    writeSmosFile file sf
                    startupSpec (WorkflowDirSpecAbsolute wd) file
      describe "an unspecified" $ do
        describe "nonexistent workflow dir" $ do
          specify "on a nonexistent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \homeRel ->
                forAllValid $ \rf ->
                  withSystemTempDir "smos-test" $ \td -> do
                    let home = td </> homeRel
                    let file = td </> rf
                    setEnv "HOME" $ fromAbsDir home
                    startupSpec (WorkflowDirSpecInHome rd) file
          specify "on an existent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \homeRel ->
                forAllValid $ \rf ->
                  forAllValid $ \sf ->
                    withSystemTempDir "smos-test" $ \td -> do
                      let home = td </> homeRel
                      let file = td </> rf
                      writeSmosFile file sf
                      setEnv "HOME" $ fromAbsDir home
                      startupSpec (WorkflowDirSpecInHome rd) file
        describe "existent workflow dir" $ do
          specify "on a nonexistent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \homeRel ->
                forAllValid $ \rf ->
                  withSystemTempDir "smos-test" $ \td -> do
                    let home = td </> homeRel
                    ensureDir $ home </> rd
                    let file = td </> rf
                    setEnv "HOME" $ fromAbsDir home
                    startupSpec (WorkflowDirSpecInHome rd) file
          specify "on an existent file works fine" $
            forAllValid $ \rd ->
              forAllValid $ \homeRel ->
                forAllValid $ \rf ->
                  forAllValid $ \sf ->
                    withSystemTempDir "smos-test" $ \td -> do
                      let home = td </> homeRel
                      ensureDir $ home </> rd
                      let file = td </> rf
                      writeSmosFile file sf
                      setEnv "HOME" $ fromAbsDir home
                      startupSpec (WorkflowDirSpecInHome rd) file
