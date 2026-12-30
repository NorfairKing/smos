module Smos.Data.NewFile
  ( NewFileResult (..),
    writeNewFileWith,
  )
where

import Control.Exception
import Control.Monad
import Path
import Path.IO
import System.IO.Error
import System.Posix.IO

data NewFileResult
  = NewFileResultWritten
  | NewFileResultAlreadyExists
  deriving (Show, Eq)

-- | Write a file, but only if there is nothing at its path yet.
--
-- The path is claimed by creating an empty file there before the given function writes to it, so that nothing that appears there in the meantime is overwritten.
-- The empty file is removed again if writing fails.
writeNewFileWith :: (Path Abs File -> IO ()) -> Path Abs File -> IO NewFileResult
writeNewFileWith write path = do
  ensureDir $ parent path
  let flags =
        defaultFileFlags
          { exclusive = True,
            creat = Just 0o666
          }
  claimed <-
    tryJust (guard . isAlreadyExistsError) $
      bracket (openFd (fromAbsFile path) WriteOnly flags) closeFd (const (pure ()))
  case claimed of
    Left () -> pure NewFileResultAlreadyExists
    Right () -> do
      write path `onException` ignoringAbsence (removeFile path)
      pure NewFileResultWritten
