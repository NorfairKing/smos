{-# LANGUAGE LambdaCase #-}

module Smos.Directory.ShouldPrint where

import Control.Monad.IO.Class
import System.IO

data ShouldPrint
  = ShouldPrintError
  | ShouldPrintWarning !Handle
  | ShouldPrintDont

printErrorMessage :: (MonadIO m) => ShouldPrint -> String -> m ()
printErrorMessage = \case
  ShouldPrintDont -> const $ pure ()
  ShouldPrintWarning h -> liftIO . hPutStrLn h
  ShouldPrintError -> error
