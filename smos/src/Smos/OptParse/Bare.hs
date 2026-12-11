module Smos.OptParse.Bare
  ( getBareInstructions,
    BareInstructions (..),
    bareInstructionsParser,
    editorParser,
  )
where

import OptEnvConf
import Paths_smos (version)
import Smos.Types

getBareInstructions :: IO BareInstructions
getBareInstructions = runParser version "Smos TUI editor" bareInstructionsParser

data BareInstructions = BareInstructions
  { bareInstructionsStartingPath :: !(Maybe StartingPath),
    bareInstructionsEditor :: !(Maybe String)
  }
  deriving (Show, Eq)

bareInstructionsParser :: Parser BareInstructions
bareInstructionsParser =
  BareInstructions
    <$> optional settingsParser
    <*> editorParser

editorParser :: Parser (Maybe String)
editorParser =
  optional $
    setting
      [ help "The editor to edit the contents of an entry with",
        reader str,
        env "EDITOR",
        metavar "EDITOR"
      ]
