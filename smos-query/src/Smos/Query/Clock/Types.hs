module Smos.Query.Clock.Types where

import Data.Text (Text)
import Data.Time
import Path
import Smos.Data

data ClockTableRow
  = ClockTableRowBlockTitle !Text
  | ClockTableRowFile !(Path Rel File) !NominalDiffTime
  | ClockTableRowEntry
      !Int -- Levels deep (0 is the top level)
      !Header
      !NominalDiffTime -- Time on this individual header
      !NominalDiffTime -- Total time for this subtree
  | ClockTableRowBlockTotal !NominalDiffTime
  | ClockTableRowAllTotal !NominalDiffTime
