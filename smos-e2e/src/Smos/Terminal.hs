{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Terminal where

import Autodocodec
import Conduit
import Data.Aeson (FromJSON)
import Data.ByteString (ByteString)
import Data.Word
import Graphics.Vty.Platform.Unix.Output.TerminfoBased (setWindowSize)
import System.Posix
import UnliftIO

data TerminalHandle = TerminalHandle
  { terminalHandleMasterHandle :: !Handle,
    terminalHandleSlaveHandle :: !Handle,
    terminalHandleResizeFd :: !Fd,
    terminalHandleAsync :: !(Async ())
  }

withTerminal :: (MonadUnliftIO m) => (Handle -> Fd -> m ()) -> (TerminalHandle -> m a) -> m a
withTerminal programFunc func = do
  (masterFd, slaveFd) <- liftIO openPseudoTerminal
  let terminalHandleResizeFd = slaveFd
  terminalHandleMasterHandle <- liftIO $ fdToHandle masterFd
  flip finally (hClose terminalHandleMasterHandle) $ do
    terminalHandleSlaveHandle <- liftIO $ fdToHandle slaveFd
    flip finally (hClose terminalHandleSlaveHandle) $ do
      let runProgram = programFunc terminalHandleSlaveHandle terminalHandleResizeFd
      withAsync runProgram $ \terminalHandleAsync -> do
        liftIO $ setWindowSize terminalHandleResizeFd (80, 24)
        let th = TerminalHandle {..}
        func th

terminalInputSink :: (MonadIO m) => TerminalHandle -> ConduitT ByteString o m ()
terminalInputSink = sinkHandle . terminalHandleMasterHandle

terminalOutputSource :: (MonadIO m) => TerminalHandle -> ConduitT i ByteString m ()
terminalOutputSource = sourceHandle . terminalHandleMasterHandle

data TerminalSize = TerminalSize
  { terminalSizeWidth :: !Word16,
    terminalSizeHeight :: !Word16
  }
  deriving (FromJSON) via (Autodocodec TerminalSize)

instance HasCodec TerminalSize where
  codec =
    object "TerminalSize" $
      TerminalSize
        <$> requiredField "width" "the number of columns" .= terminalSizeWidth
        <*> requiredField "height" "the number of rows" .= terminalSizeHeight

terminalResize :: TerminalHandle -> TerminalSize -> IO ()
terminalResize TerminalHandle {..} TerminalSize {..} =
  setWindowSize terminalHandleResizeFd (fromIntegral terminalSizeWidth, fromIntegral terminalSizeHeight)
