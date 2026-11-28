{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.CLI.Prompt
  ( YesNo (..),
    promptYesNo,
    promptUntil,
    promptSecret,
    prompt,
    -- Internals
    yesNoPromptText,
    parseYesNo,
  )
where

import Control.Exception
import Control.Monad
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Validity
import GHC.Generics (Generic)
import System.IO (hFlush, hGetEcho, hSetEcho, stdin, stdout)

promptYesNo :: YesNo -> Text -> IO YesNo
promptYesNo def p = do
  rs <- prompt $ T.pack (concat [T.unpack p, " ", T.unpack (yesNoPromptText def)])
  pure $ fromMaybe def $ parseYesNo rs

data YesNo
  = YesNoYes
  | YesNoNo
  deriving (Show, Generic)

instance Validity YesNo

yesNoPromptText :: YesNo -> Text
yesNoPromptText =
  \case
    YesNoYes -> "[Y/n]"
    YesNoNo -> "[y/N]"

parseYesNo :: Text -> Maybe YesNo
parseYesNo =
  \case
    "yes" -> pure YesNoYes
    "y" -> pure YesNoYes
    "no" -> pure YesNoNo
    "n" -> pure YesNoNo
    _ -> Nothing

promptUntil :: Text -> (Text -> Maybe a) -> IO a
promptUntil p = promptRawUntil p prompt

promptRawUntil :: Text -> (Text -> IO Text) -> (Text -> Maybe a) -> IO a
promptRawUntil p pf func = do
  s <- pf p
  case func s of
    Nothing -> promptUntil p func
    Just a -> pure a

prompt :: Text -> IO Text
prompt = promptRaw True

promptSecret :: Text -> IO Text
promptSecret = promptRaw False

promptRaw :: Bool -> Text -> IO Text
promptRaw b p = do
  TIO.putStr p
  TIO.putStr " > "
  hFlush stdout
  pass <- withEcho b TIO.getLine
  unless b $ putChar '\n'
  return pass

withEcho :: Bool -> IO a -> IO a
withEcho echo action = do
  old <- hGetEcho stdin
  bracket_ (hSetEcho stdin echo) (hSetEcho stdin old) action
