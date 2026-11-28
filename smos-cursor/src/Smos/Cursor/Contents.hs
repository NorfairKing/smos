{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Cursor.Contents
  ( ContentsCursor (..),
    makeContentsCursor,
    makeContentsCursorWithSelection,
    rebuildContentsCursor,
    emptyContentsCursor,
    nullContentsCursor,
    contentsCursorSelection,
    contentsCursorSelectPrevLine,
    contentsCursorSelectPrevLineOrTheStartOfThisLine,
    contentsCursorSelectNextLine,
    contentsCursorSelectNextLineOrTheEndOfThisLine,
    contentsCursorSelectFirstLine,
    contentsCursorSelectLastLine,
    contentsCursorSelectPrevChar,
    contentsCursorSelectNextChar,
    contentsCursorSelectPrevWord,
    contentsCursorSelectNextWord,
    contentsCursorSelectBeginWord,
    contentsCursorSelectEndWord,
    contentsCursorIndexOnLine,
    contentsCursorSelectIndexOnLine,
    contentsCursorInsertChar,
    contentsCursorAppendChar,
    contentsCursorInsertNewline,
    contentsCursorAppendNewline,
    contentsCursorRemove,
    contentsCursorDelete,
    contentsCursorSelectStartOfLine,
    contentsCursorSelectEndOfLine,
  )
where

import Control.DeepSeq
import Cursor.TextField
import Cursor.Types
import Data.Validity
import GHC.Generics
import Lens.Micro
import Smos.Data.Types

newtype ContentsCursor = ContentsCursor
  { unContentsCursor :: TextFieldCursor
  }
  deriving (Show, Eq, Generic)

instance Validity ContentsCursor where
  validate cc@ContentsCursor {..} =
    mconcat
      [ genericValidate cc,
        decorate "The resulting Contents is valid" $
          case parseContents (rebuildTextFieldCursor unContentsCursor) of
            Left err -> invalid (renderValidationChains err)
            Right t -> validate t
      ]

instance NFData ContentsCursor

contentsCursorTextFieldCursorL :: Lens' ContentsCursor TextFieldCursor
contentsCursorTextFieldCursorL =
  lens unContentsCursor $ \contentsc textc ->
    contentsc {unContentsCursor = textc}

makeContentsCursor :: Contents -> ContentsCursor
makeContentsCursor = ContentsCursor . makeTextFieldCursor . unContents

makeContentsCursorWithSelection :: Int -> Int -> Contents -> Maybe ContentsCursor
makeContentsCursorWithSelection x y =
  fmap ContentsCursor . makeTextFieldCursorWithSelection x y . unContents

rebuildContentsCursor :: ContentsCursor -> Contents
rebuildContentsCursor = Contents . rebuildTextFieldCursor . unContentsCursor

emptyContentsCursor :: ContentsCursor
emptyContentsCursor = ContentsCursor emptyTextFieldCursor

nullContentsCursor :: ContentsCursor -> Bool
nullContentsCursor = nullTextFieldCursor . unContentsCursor

contentsCursorSelection :: ContentsCursor -> (Int, Int)
contentsCursorSelection = textFieldCursorSelection . unContentsCursor

contentsCursorSelectPrevLine :: ContentsCursor -> Maybe ContentsCursor
contentsCursorSelectPrevLine = contentsCursorTextFieldCursorL textFieldCursorSelectPrevLine

contentsCursorSelectPrevLineOrTheStartOfThisLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectPrevLineOrTheStartOfThisLine =
  contentsCursorTextFieldCursorL
    %~ ( \tc -> case textFieldCursorSelectPrevLine tc of
           Nothing -> textFieldCursorSelectStartOfLine tc
           Just tc' -> tc'
       )

contentsCursorSelectNextLine :: ContentsCursor -> Maybe ContentsCursor
contentsCursorSelectNextLine = contentsCursorTextFieldCursorL textFieldCursorSelectNextLine

contentsCursorSelectNextLineOrTheEndOfThisLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectNextLineOrTheEndOfThisLine =
  contentsCursorTextFieldCursorL
    %~ ( \tc -> case textFieldCursorSelectNextLine tc of
           Nothing -> textFieldCursorSelectEndOfLine tc
           Just tc' -> tc'
       )

contentsCursorSelectFirstLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectFirstLine = contentsCursorTextFieldCursorL %~ textFieldCursorSelectFirstLine

contentsCursorSelectLastLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectLastLine = contentsCursorTextFieldCursorL %~ textFieldCursorSelectLastLine

contentsCursorSelectPrevChar :: ContentsCursor -> Maybe ContentsCursor
contentsCursorSelectPrevChar = contentsCursorTextFieldCursorL textFieldCursorSelectPrevChar

contentsCursorSelectNextChar :: ContentsCursor -> Maybe ContentsCursor
contentsCursorSelectNextChar = contentsCursorTextFieldCursorL textFieldCursorSelectNextChar

contentsCursorSelectPrevWord :: ContentsCursor -> ContentsCursor
contentsCursorSelectPrevWord = contentsCursorTextFieldCursorL %~ textFieldCursorSelectPrevWord

contentsCursorSelectNextWord :: ContentsCursor -> ContentsCursor
contentsCursorSelectNextWord = contentsCursorTextFieldCursorL %~ textFieldCursorSelectNextWord

contentsCursorSelectBeginWord :: ContentsCursor -> ContentsCursor
contentsCursorSelectBeginWord = contentsCursorTextFieldCursorL %~ textFieldCursorSelectBeginWord

contentsCursorSelectEndWord :: ContentsCursor -> ContentsCursor
contentsCursorSelectEndWord = contentsCursorTextFieldCursorL %~ textFieldCursorSelectEndWord

contentsCursorIndexOnLine :: ContentsCursor -> Int
contentsCursorIndexOnLine = textFieldCursorIndexOnLine . unContentsCursor

contentsCursorSelectIndexOnLine :: Int -> ContentsCursor -> ContentsCursor
contentsCursorSelectIndexOnLine i =
  contentsCursorTextFieldCursorL %~ textFieldCursorSelectIndexOnLine i

contentsCursorInsertChar :: Char -> Maybe ContentsCursor -> Maybe ContentsCursor
contentsCursorInsertChar c mcc =
  constructValid
    =<< ContentsCursor <$> textFieldCursorInsertChar c (unContentsCursor <$> mcc)

contentsCursorAppendChar :: Char -> Maybe ContentsCursor -> Maybe ContentsCursor
contentsCursorAppendChar c mcc =
  constructValid
    =<< ContentsCursor <$> textFieldCursorAppendChar c (unContentsCursor <$> mcc)

contentsCursorInsertNewline :: Maybe ContentsCursor -> ContentsCursor
contentsCursorInsertNewline cc =
  ContentsCursor $ textFieldCursorInsertNewline $ unContentsCursor <$> cc

contentsCursorAppendNewline :: Maybe ContentsCursor -> ContentsCursor
contentsCursorAppendNewline cc =
  ContentsCursor $ textFieldCursorAppendNewline $ unContentsCursor <$> cc

contentsCursorRemove :: ContentsCursor -> Maybe (DeleteOrUpdate ContentsCursor)
contentsCursorRemove =
  focusPossibleDeleteOrUpdate contentsCursorTextFieldCursorL textFieldCursorRemove

contentsCursorDelete :: ContentsCursor -> Maybe (DeleteOrUpdate ContentsCursor)
contentsCursorDelete =
  focusPossibleDeleteOrUpdate contentsCursorTextFieldCursorL textFieldCursorDelete

contentsCursorSelectStartOfLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectStartOfLine = contentsCursorTextFieldCursorL %~ textFieldCursorSelectStartOfLine

contentsCursorSelectEndOfLine :: ContentsCursor -> ContentsCursor
contentsCursorSelectEndOfLine = contentsCursorTextFieldCursorL %~ textFieldCursorSelectEndOfLine
