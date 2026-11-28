{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

module Smos.Cursor.Logbook
  ( LogbookCursor (..),
    makeLogbookCursor,
    rebuildLogbookCursor,
    logbookCursorClockIn,
    logbookCursorClockOut,
  )
where

import Control.DeepSeq
import Cursor.Simple.List.NonEmpty
import qualified Data.List.NonEmpty as NE
import Data.Time
import Data.Validity
import Data.Validity.Time ()
import GHC.Generics (Generic)
import Smos.Data

data LogbookCursor
  = LogbookCursorOpen !UTCTime !(Maybe (NonEmptyCursor LogbookEntry))
  | LogbookCursorClosed !(Maybe (NonEmptyCursor LogbookEntry))
  deriving (Show, Eq, Generic)

instance Validity LogbookCursor where
  validate lbc =
    mconcat
      [ genericValidate lbc,
        decorate "It rebuilds to a valid logbook" $ validate $ rebuildLogbookCursor lbc
      ]

instance NFData LogbookCursor

makeLogbookCursor :: Logbook -> LogbookCursor
makeLogbookCursor =
  \case
    (LogbookOpen ut es) -> LogbookCursorOpen ut $ makeNonEmptyCursor <$> NE.nonEmpty es
    (LogbookClosed es) -> LogbookCursorClosed $ makeNonEmptyCursor <$> NE.nonEmpty es

rebuildLogbookCursor :: LogbookCursor -> Logbook
rebuildLogbookCursor =
  \case
    LogbookCursorOpen ut mnec -> LogbookOpen ut $ maybe [] (NE.toList . rebuildNonEmptyCursor) mnec
    LogbookCursorClosed mnec -> LogbookClosed $ maybe [] (NE.toList . rebuildNonEmptyCursor) mnec

logbookCursorClockIn :: UTCTime -> LogbookCursor -> Maybe LogbookCursor
logbookCursorClockIn utct =
  \case
    LogbookCursorClosed lbes -> constructValid $ LogbookCursorOpen (mkImpreciseUTCTime utct) lbes
    LogbookCursorOpen _ _ -> Nothing

logbookCursorClockOut :: UTCTime -> LogbookCursor -> Maybe LogbookCursor
logbookCursorClockOut utct =
  \case
    LogbookCursorOpen u lbes -> do
      e <- mkLogbookEntry u utct
      constructValid $
        LogbookCursorClosed $
          Just $
            case lbes of
              Nothing -> singletonNonEmptyCursor e
              Just ne -> nonEmptyCursorInsertAtStart e ne
    LogbookCursorClosed _ -> Nothing
