{-# LANGUAGE TypeApplications #-}

module Smos.Directory.StreamingSpec (spec) where

import Cursor.Forest
import Cursor.List.NonEmpty
import Cursor.Tree
import Data.GenValidity.Containers ()
import Data.List.NonEmpty (NonEmpty (..))
import Data.Tree
import Smos.Data.Gen ()
import Smos.Directory.Streaming
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "forestCursors" $ do
    it "produces valid forests" $ producesValid (forestCursors @Word)
    it "produces congruent forests" $
      forAllValid $ \f ->
        () <$ forestCursors @Word f `shouldBe` () <$ f
    it "works for this simple case" $
      concatMap flatten (forestCursors [Node 'a' [Node 'b' []], Node 'c' []])
        `shouldBe` [ ForestCursor
                       { forestCursorListCursor =
                           NonEmptyCursor
                             { nonEmptyCursorPrev = [],
                               nonEmptyCursorCurrent =
                                 TreeCursor
                                   { treeAbove = Nothing,
                                     treeCurrent = 'a',
                                     treeBelow = OpenForest (CNode 'b' EmptyCForest :| [])
                                   },
                               nonEmptyCursorNext = [CNode 'c' EmptyCForest]
                             }
                       },
                     ForestCursor
                       { forestCursorListCursor =
                           NonEmptyCursor
                             { nonEmptyCursorPrev = [],
                               nonEmptyCursorCurrent =
                                 TreeCursor
                                   { treeAbove =
                                       Just
                                         ( TreeAbove
                                             { treeAboveLefts = [],
                                               treeAboveAbove = Nothing,
                                               treeAboveNode = 'a',
                                               treeAboveRights = []
                                             }
                                         ),
                                     treeCurrent = 'b',
                                     treeBelow = EmptyCForest
                                   },
                               nonEmptyCursorNext = [CNode 'c' EmptyCForest]
                             }
                       },
                     ForestCursor
                       { forestCursorListCursor =
                           NonEmptyCursor
                             { nonEmptyCursorPrev = [CNode 'a' (OpenForest (CNode 'b' EmptyCForest :| []))],
                               nonEmptyCursorCurrent =
                                 TreeCursor
                                   { treeAbove = Nothing,
                                     treeCurrent = 'c',
                                     treeBelow = EmptyCForest
                                   },
                               nonEmptyCursorNext = []
                             }
                       }
                   ]
