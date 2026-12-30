{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Smos.CLI.Logging
  ( runFilteredLogger,
    LogLevel (..),
  )
where

import Autodocodec
import Control.Arrow (left)
import Control.Monad.IO.Class
import Control.Monad.Logger
import qualified Data.Text as T
import OptEnvConf
import Text.Read

runFilteredLogger :: (MonadIO m) => LogLevel -> LoggingT m a -> m a
runFilteredLogger logLevel =
  runStderrLoggingT
    . filterLogger (\_ ll -> ll >= logLevel)

instance HasCodec LogLevel where
  codec =
    named "LogLevel" $
      bimapCodec (left renderLogLevelParseError . parseLogLevel) renderLogLevel codec
        <??> [ "The log level to use, options:",
               T.pack $ show @[String] $ map renderLogLevel logLevelOptions
             ]

instance OptEnvConf.HasParser LogLevel where
  settingsParser =
    setting $
      concat
        [ [ OptEnvConf.help "Minimal severity of log messages",
            name "log-level",
            reader $ OptEnvConf.eitherReader (left renderLogLevelParseError . parseLogLevel),
            OptEnvConf.metavar "LOG_LEVEL",
            valueWithShown renderLogLevel LevelInfo
          ],
          map (example . renderLogLevel) logLevelOptions
        ]

logLevelOptions :: [LogLevel]
logLevelOptions = [LevelDebug, LevelInfo, LevelWarn, LevelError]

newtype LogLevelParseError = LogLevelParseErrorUnknown String

renderLogLevelParseError :: LogLevelParseError -> String
renderLogLevelParseError = \case
  LogLevelParseErrorUnknown s -> concat ["Unknown log level: ", show @String s]

parseLogLevel :: String -> Either LogLevelParseError LogLevel
parseLogLevel s = case readMaybe $ concat ["Level", s] of
  Nothing -> Left $ LogLevelParseErrorUnknown s
  Just ll -> Right ll

renderLogLevel :: LogLevel -> String
renderLogLevel = drop 5 . show @LogLevel
