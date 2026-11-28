{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-unused-pattern-binds #-}

module Smos.Draw.Report
  ( drawReportCursor,
  )
where

import Brick.Types as B
import Brick.Widgets.Core as B
import Cursor.Brick
import Cursor.List.NonEmpty (foldNonEmptyCursor)
import Cursor.Simple.List.NonEmpty
import Cursor.Simple.Map
import Data.Foldable
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe
import qualified Data.Text as T
import Data.Time
import Path
import Smos.Actions
import Smos.CLI.Formatting
import Smos.Cursor.Report.Entry
import Smos.Data
import Smos.Draw.Base
import Smos.Report.Filter
import Smos.Report.Ongoing
import Smos.Report.Projection
import Smos.Report.Stuck
import Smos.Report.Time
import Smos.Style
import Smos.Types
import Text.Printf

drawReportCursor :: Select -> ReportCursor -> Drawer
drawReportCursor s = \case
  ReportCursorNextActions narc -> drawNextActionReportCursor s narc
  ReportCursorWaiting wrc -> drawWaitingReportCursor s wrc
  ReportCursorOngoing wrc -> drawOngoingReportCursor s wrc
  ReportCursorTimestamps tsrc -> drawTimestampsReportCursor s tsrc
  ReportCursorStuck src -> drawStuckReportCursor s src
  ReportCursorWork wrc -> drawWorkReportCursor s wrc

drawNextActionReportCursor :: Select -> NextActionReportCursor -> Drawer
drawNextActionReportCursor s NextActionReportCursor {..} = do
  ercw <- drawEntryReportCursorSimple drawNextActionEntryCursor s nextActionReportCursorEntryReportCursor
  pure $ withHeading (str "Next Action Report") $ padAll 1 ercw

drawNextActionEntryCursor :: Select -> EntryReportEntryCursor (TodoState, UTCTime) -> Drawer' [Widget ResourceName]
drawNextActionEntryCursor s EntryReportEntryCursor {..} =
  pure $
    let sel = withVisibleSelected s . withSelPointer s
        (ts, _) = entryReportEntryCursorVal
     in [ drawFilePathInReport entryReportEntryCursorFilePath,
          drawTodoState ts,
          sel $ drawHeader $ entryHeader $ forestCursorCurrent entryReportEntryCursorForestCursor
        ]

drawWaitingReportCursor :: Select -> WaitingReportCursor -> Drawer
drawWaitingReportCursor s WaitingReportCursor {..} = do
  ercw <-
    drawEntryReportCursorWithHeader
      [ str "file",
        withAttr headerAttr $ str "header",
        withAttr (todoStateSpecificAttr "WAITING") $ str "waiting",
        str "threshold"
      ]
      drawWaitingEntryCursor
      s
      unWaitingReportCursor
  pure $ withHeading (str "Waiting Report") $ padAll 1 ercw

drawWaitingEntryCursor :: Select -> EntryReportEntryCursor (UTCTime, Maybe Time) -> Drawer' [Widget ResourceName]
drawWaitingEntryCursor s EntryReportEntryCursor {..} = do
  now <- asks drawEnvNow

  let (ts, mThreshold) = entryReportEntryCursorVal
  defaultThreshold <- asks drawEnvWaitingThreshold
  let threshold = fromMaybe defaultThreshold mThreshold

  let sel = withVisibleSelected s . withSelPointer s
  pure
    [ drawFilePathInReport entryReportEntryCursorFilePath,
      sel $ drawHeader $ entryHeader $ forestCursorCurrent entryReportEntryCursorForestCursor,
      daysSinceWidgetWithThreshold threshold now ts,
      maybe (str " ") drawTime mThreshold
    ]

daysSinceWidgetWithThreshold :: Time -> UTCTime -> UTCTime -> Widget n
daysSinceWidgetWithThreshold threshold = daysSinceWidget (floor $ timeNominalDiffTime threshold / nominalDay)

daysSinceWidget :: Word -> UTCTime -> UTCTime -> Widget n
daysSinceWidget threshold now t = withAttr style $ str $ concat [show i, " days"]
  where
    th1 = fromIntegral threshold :: Int
    th2 = floor ((fromIntegral threshold :: Double) / 3 * 2) :: Int
    th3 = floor ((fromIntegral threshold :: Double) / 3) :: Int
    style
      | i >= th1 = waitingReportLongWait
      | i >= th2 = waitingReportMidWait
      | i >= th3 = waitingReportShortWait
      | otherwise = waitingReportNoWait
    i = daysSince now t

drawOngoingReportCursor :: Select -> OngoingReportCursor -> Drawer
drawOngoingReportCursor s OngoingReportCursor {..} = do
  ercw <-
    drawEntryReportCursorSimple
      drawOngoingEntryCursor
      s
      unOngoingReportCursor
  pure $ withHeading (str "Ongoing Report") $ padAll 1 ercw

drawEntryReportCursorWithHeader ::
  [Widget ResourceName] -> (Select -> EntryReportEntryCursor a -> Drawer' [Widget ResourceName]) -> Select -> EntryReportCursor a -> Drawer
drawEntryReportCursorWithHeader h go = drawEntryReportCursor $ \s mnec ->
  case mnec of
    Nothing -> pure $ txtWrap "Empty report"
    Just wecs ->
      verticalNonEmptyCursorTableWithHeaderM
        (go SelectNotSelected)
        (go s)
        (go SelectNotSelected)
        (map (withDefAttr projectionHeaderAttr) h)
        wecs

drawEntryReportCursorSimple ::
  (Select -> EntryReportEntryCursor a -> Drawer' [Widget ResourceName]) -> Select -> EntryReportCursor a -> Drawer
drawEntryReportCursorSimple go = drawEntryReportCursor $ \s mnec ->
  case mnec of
    Nothing -> pure $ txtWrap "Empty report"
    Just wecs ->
      verticalNonEmptyCursorTableM
        (go SelectNotSelected)
        (go s)
        (go SelectNotSelected)
        wecs

drawEntryReportCursor :: (Select -> Maybe (NonEmptyCursor (EntryReportEntryCursor a)) -> Drawer) -> Select -> EntryReportCursor a -> Drawer
drawEntryReportCursor func s erc = do
  tableW <- drawEntryReportCursorTable func s erc
  pure $
    vBox
      [ ( case s of
            SelectMaybeSelected -> viewport ResourceNameViewport Vertical
            SelectNotSelected -> id
        )
          tableW,
        drawEntryReportCursorFilter s erc
      ]

drawEntryReportCursorTable :: (Select -> Maybe (NonEmptyCursor (EntryReportEntryCursor a)) -> Drawer) -> Select -> EntryReportCursor a -> Drawer
drawEntryReportCursorTable func s EntryReportCursor {..} = do
  func
    ( case entryReportCursorSelection of
        EntryReportCursorSelectionFilterSelected -> SelectNotSelected
        EntryReportCursorSelectionSelected -> s
    )
    entryReportCursorSelectedEntryReportEntryCursors

drawEntryReportCursorTableSimple :: (Select -> EntryReportEntryCursor a -> Drawer' [Widget ResourceName]) -> Select -> EntryReportCursor a -> Drawer
drawEntryReportCursorTableSimple go s EntryReportCursor {..} = case entryReportCursorSelectedEntryReportEntryCursors of
  Nothing -> pure $ txtWrap "Empty report"
  Just ercs -> verticalNonEmptyCursorTableM (go SelectNotSelected) (go s) (go SelectNotSelected) ercs

drawEntryReportCursorFilter :: Select -> EntryReportCursor a -> Widget ResourceName
drawEntryReportCursorFilter s EntryReportCursor {..} =
  ( case entryReportCursorSelection of
      EntryReportCursorSelectionFilterSelected -> withAttr selectedAttr
      EntryReportCursorSelectionSelected -> id
  )
    $ let ms =
            case entryReportCursorSelection of
              EntryReportCursorSelectionFilterSelected -> s
              EntryReportCursorSelectionSelected -> SelectNotSelected
       in hBox [textLineWidget "Filter:", txt " ", drawTextCursor ms entryReportCursorFilterBar]

drawTimestampsReportCursor :: Select -> TimestampsReportCursor -> Drawer
drawTimestampsReportCursor s TimestampsReportCursor {..} = do
  lt <- asks drawEnvNowLocal
  tsrw <-
    drawEntryReportCursor
      ( \s' mnec ->
          case mnec of
            Nothing -> pure $ txtWrap "Empty timestamps report"
            Just tsecs -> do
              ws <- mapM (drawTimestampReportLine s') $ makeTimestampReportLines lt tsecs
              pure $ tableWidget ws
      )
      s
      unTimestampsReportCursor
  pure $
    withHeading (str "Agenda Report: Today") $
      padAll 1 tsrw

data TimestampsReportLine
  = TimestampsReportLineSelectedEntry !(EntryReportEntryCursor TimestampsEntryCursor)
  | TimestampsReportLineEntry !(EntryReportEntryCursor TimestampsEntryCursor)
  | TimestampsReportLineNow !LocalTime
  | TimestampsReportLineHour !Int

makeTimestampReportLines :: LocalTime -> NonEmptyCursor (EntryReportEntryCursor TimestampsEntryCursor) -> [TimestampsReportLine]
makeTimestampReportLines lt = foldNonEmptyCursor $ \befores current afters ->
  insertReportNowLine lt $ insertReportHourLines lt $ concat [map TimestampsReportLineEntry befores, [TimestampsReportLineSelectedEntry current], map TimestampsReportLineEntry afters]

drawTimestampReportLine :: Select -> TimestampsReportLine -> Drawer' [Widget ResourceName]
drawTimestampReportLine s = \case
  TimestampsReportLineSelectedEntry tsec -> drawTimestampsEntryCursor s tsec
  TimestampsReportLineEntry tsec -> drawTimestampsEntryCursor SelectNotSelected tsec
  TimestampsReportLineNow now ->
    pure $
      map
        (withAttr agendaReportNowLineAttr)
        [ str $ formatTime defaultTimeLocale "%H:%M:%S" now,
          str "--------",
          str "---",
          str "---",
          str "------------",
          str "---"
        ]
  TimestampsReportLineHour i ->
    pure
      [ str (printf "%02d:00   " i),
        empty,
        empty,
        empty,
        empty,
        empty
      ]
  where
    empty = str " "

insertReportHourLines :: LocalTime -> [TimestampsReportLine] -> [TimestampsReportLine]
insertReportHourLines lt = go [8 .. 18]
  where
    today = localDay lt
    go hs [] = map TimestampsReportLineHour hs
    go [] es = es
    go (h : hs) (e : es) =
      let alt = timestampsReportLineLocalTime lt e
          hlt = hourLineLocalTime today h
       in if alt < hlt
            then e : go (h : hs) es
            else TimestampsReportLineHour h : go hs (e : es)

timestampsReportLineLocalTime :: LocalTime -> TimestampsReportLine -> LocalTime
timestampsReportLineLocalTime nowLocal = \case
  TimestampsReportLineSelectedEntry tec -> timestampLocalTime $ timestampsEntryCursorTimestamp $ entryReportEntryCursorVal tec
  TimestampsReportLineEntry tec -> timestampLocalTime $ timestampsEntryCursorTimestamp $ entryReportEntryCursorVal tec
  TimestampsReportLineNow lt -> lt
  TimestampsReportLineHour h -> hourLineLocalTime (localDay nowLocal) h

hourLineLocalTime :: Day -> Int -> LocalTime
hourLineLocalTime d h = LocalTime d (TimeOfDay h 0 0)

insertReportNowLine :: LocalTime -> [TimestampsReportLine] -> [TimestampsReportLine]
insertReportNowLine lt = go
  where
    nowL = TimestampsReportLineNow lt
    go = \case
      [] -> [nowL]
      (x : xs) ->
        if lt <= timestampsReportLineLocalTime lt x
          then nowL : x : xs
          else x : go xs

drawTimestampsEntryCursor :: Select -> EntryReportEntryCursor TimestampsEntryCursor -> Drawer' [Widget ResourceName]
drawTimestampsEntryCursor s EntryReportEntryCursor {..} = do
  let sel = withVisibleSelected s . withSelPointer s
  let e = forestCursorCurrent entryReportEntryCursorForestCursor
  let TimestampsEntryCursor {..} = entryReportEntryCursorVal
  tsw <- drawTimestampPrettyRelative timestampsEntryCursorTimestamp
  let mTime = case timestampsEntryCursorTimestamp of
        TimestampDay _ -> Nothing
        TimestampLocalTime lt -> Just $ localTimeOfDay lt
  pure
    [ maybe (str "     ") (str . formatTime defaultTimeLocale "%H:%M") mTime,
      withAttr agendaReportRelativeAttr tsw,
      drawTimestampName timestampsEntryCursorTimestampName,
      maybe (str " ") drawTodoState $ entryState e,
      sel $ drawHeader $ entryHeader e,
      str $ fromRelFile entryReportEntryCursorFilePath
    ]

drawStuckReportCursor :: Select -> StuckReportCursor -> Drawer
drawStuckReportCursor s StuckReportCursor {..} = do
  sprw <- case unStuckReportCursor of
    Nothing -> pure $ str "Empty stuck projects report"
    Just wecs -> verticalNonEmptyCursorTableM (drawStuckReportEntry SelectNotSelected) (drawStuckReportEntry s) (drawStuckReportEntry SelectNotSelected) wecs
  pure $ withHeading (str "Stuck Projects Report") $ padAll 1 sprw

drawStuckReportEntry :: Select -> StuckReportEntry -> Drawer' [Widget ResourceName]
drawStuckReportEntry s StuckReportEntry {..} = do
  now <- asks drawEnvNow
  threshold <- asks drawEnvStuckThreshold
  let sel = withVisibleSelected s . withSelPointer s
  pure
    [ drawFilePathInReport stuckReportEntryFilePath,
      maybe (str " ") drawTodoState stuckReportEntryState,
      sel $ drawHeader stuckReportEntryHeader,
      maybe
        (str " ")
        (\ts -> if ts > now then str "future" else daysSinceWidgetWithThreshold threshold now ts)
        stuckReportEntryLatestChange
    ]

drawWorkReportCursor :: Select -> WorkReportCursor -> Drawer
drawWorkReportCursor s wrc@WorkReportCursor {..} = do
  let WorkReportCursor _ _ _ _ _ _ _ _ _ _ = undefined
  DrawWorkEnv {..} <- asks drawEnvWorkDrawEnv
  let selectIf :: WorkReportCursorSelection -> Select
      selectIf sel =
        if workReportCursorSelection == sel
          then s
          else SelectNotSelected
  let warningSection title mkW = do
        w <- mkW
        pure $
          vBox
            [ withAttr workReportWarningAttr $ str (concat ["WARNING: ", title]),
              w
            ]
  let titleSection :: String -> Drawer' (Widget ResourceName) -> Drawer' (Widget ResourceName)
      titleSection title mkW = do
        w <- mkW
        pure $
          vBox
            [ withAttr workReportTitleAttr $ str title,
              w
            ]
  let sectionGens =
        concat
          [ -- Helpful for debugging:
            -- [titleSection "Selection" $ pure $ str $ show workReportCursorSelection],
            [ titleSection "Next meeting" $
                drawNextMeetingEntryCursor (selectIf WorkReportCursorSelectionNextBeginSelected) erec
            | erec <- maybeToList workReportCursorNextBeginCursor
            ],
            [ warningSection "Entries without context" $
                drawEntryReportCursorTableSimple
                  drawWorkReportResultEntryCursor
                  (selectIf WorkReportCursorSelectionWithoutContextSelected)
                  workReportCursorEntriesWithoutContext
            | not $ workReportWithoutContextEmpty wrc
            ],
            [ let filterSection f w = warningSection (concat ["Check violation for ", T.unpack (renderFilter f)]) w
                  go f erc =
                    filterSection f $
                      drawEntryReportCursorTableSimple
                        drawWorkReportResultEntryCursor
                        SelectNotSelected
                        erc
                  goKVC kvc =
                    let (f, erc) = rebuildKeyValueCursor kvc
                     in filterSection f $
                          drawEntryReportCursorTableSimple
                            drawWorkReportResultEntryCursor
                            (selectIf WorkReportCursorSelectionCheckViolationsSelected)
                            erc
               in verticalMapCursorWidgetM go goKVC go mc
            | mc <- maybeToList workReportCursorCheckViolations
            ],
            [ titleSection "Ongoing" $
                drawEntryReportCursorTableSimple
                  drawOngoingEntryCursor
                  (selectIf WorkReportCursorSelectionOngoingSelected)
                  (unOngoingReportCursor workReportCursorOngoingEntries)
            | not $ workReportOngoingEmpty wrc
            ],
            [ titleSection "Upcoming" $
                drawEntryReportCursorTableSimple
                  drawTimestampsEntryCursor
                  (selectIf WorkReportCursorSelectionDeadlinesSelected)
                  (unTimestampsReportCursor workReportCursorDeadlinesCursor)
            | not $ workReportDeadlinesEmpty wrc
            ],
            [ warningSection "Overdue Waiting Entries" $
                drawEntryReportCursorTableSimple
                  drawWaitingEntryCursor
                  (selectIf WorkReportCursorSelectionWaitingSelected)
                  (unWaitingReportCursor workReportCursorOverdueWaiting)
            | not $ workReportOverdueWaitingEmpty wrc
            ],
            [ warningSection "Overdue Stuck Entries" $
                verticalNonEmptyCursorTableM
                  (drawStuckReportEntry SelectNotSelected)
                  (drawStuckReportEntry (selectIf WorkReportCursorSelectionStuckSelected))
                  (drawStuckReportEntry SelectNotSelected)
                  sres
            | sres <- maybeToList (unStuckReportCursor workReportCursorOverdueStuck)
            ],
            [ warningSection "Projects without a next action" $
                pure $
                  verticalNonEmptyCursorTable
                    ((: []) . drawFilePathInReport)
                    -- [allow:CommentBareTodo] Kept as a note, with no issue filed for it.
                    ((: []) . withVisibleSelected (selectIf WorkReportCursorSelectionLimboSelected) . drawFilePathInReport) -- TODO selection
                    ((: []) . drawFilePathInReport)
                    nec
            | nec <- maybeToList workReportCursorLimboProjects
            ],
            [ titleSection "Next actions" $ case entryReportCursorSelectedEntryReportEntryCursors workReportCursorResultEntries of
                Nothing -> pure $ str "No results"
                Just recs -> do
                  let go = drawWorkReportResultEntryCursor
                  verticalNonEmptyCursorTableWithHeaderM
                    (go SelectNotSelected)
                    (go (selectIf WorkReportCursorSelectionResultsSelected))
                    (go SelectNotSelected)
                    (toList (drawProjectionHeaderNE drawWorkEnvProjection))
                    recs
            ]
          ]
  sections <- sequence sectionGens
  pure $
    withHeading (str "Work Report") $
      padAll 1 $
        vBox
          [ viewport ResourceNameViewport Vertical $
              vBox $
                intersperse (str " ") sections,
            drawEntryReportCursorFilter s workReportCursorResultEntries
          ]

drawNextMeetingEntryCursor :: Select -> EntryReportEntryCursor (TimestampName, Timestamp) -> Drawer
drawNextMeetingEntryCursor s EntryReportEntryCursor {..} = do
  let sel = withVisibleSelected s . withSelPointer s
  let e = forestCursorCurrent entryReportEntryCursorForestCursor
  let (tsn, ts) = entryReportEntryCursorVal
  tsw <- drawTimestampWithPrettyRelative ts
  pure $
    hBox $
      intersperse
        (str " ")
        [ withAttr relativeTimestampAccentAttr tsw,
          drawTimestampName tsn,
          sel $ drawHeader $ entryHeader e,
          str $ fromRelFile entryReportEntryCursorFilePath
        ]

drawWorkReportResultEntryCursor :: Select -> EntryReportEntryCursor () -> Drawer' [Widget ResourceName]
drawWorkReportResultEntryCursor s erc = do
  DrawWorkEnv {..} <- asks drawEnvWorkDrawEnv
  let sel = withVisibleSelected s
  map sel . toList <$> drawProjecteeNE s (projectEntryReportEntryCursor drawWorkEnvProjection erc)

drawOngoingEntryCursor ::
  Select ->
  EntryReportEntryCursor BeginEnd ->
  Drawer' [Widget ResourceName]
drawOngoingEntryCursor s EntryReportEntryCursor {..} = do
  let sel = withVisibleSelected s
  let e = forestCursorCurrent entryReportEntryCursorForestCursor
  let (mBegin, mEnd) = renderBeginEnd entryReportEntryCursorVal
  let beginAttr = timestampNameSpecificAttr "BEGIN"
  let endAttr = timestampNameSpecificAttr "END"
  brtsw <- mapM drawTimestampPrettyRelative mBegin
  ertsw <- mapM drawTimestampPrettyRelative mEnd
  nowLocal <- asks drawEnvNowLocal
  let percentageColumn = case (,) <$> mBegin <*> mEnd of
        Nothing -> str " "
        Just (begin, end) -> str $ beginEndPercentageString nowLocal begin end
  pure $
    map
      sel
      [ str $ fromRelFile entryReportEntryCursorFilePath,
        withSelPointer s $ drawHeader $ entryHeader e,
        withAttr beginAttr $ maybe (str " ") drawTimestamp mBegin,
        withAttr agendaReportRelativeAttr $ fromMaybe (str " ") brtsw,
        str $ if isJust mBegin && isJust mEnd then "-" else " ",
        withAttr endAttr $ maybe (str " ") drawTimestamp mEnd,
        withAttr agendaReportRelativeAttr $ fromMaybe (str " ") ertsw,
        percentageColumn
      ]

drawProjectionHeaderNE :: NonEmpty Projection -> NonEmpty (Widget n)
drawProjectionHeaderNE = NE.map drawProjectionHeader

drawProjectionHeader :: Projection -> Widget n
drawProjectionHeader =
  withDefAttr projectionHeaderAttr . \case
    ProjectionOntoFile -> str "file"
    ProjectionOntoHeader -> withAttr headerAttr $ str "header"
    ProjectionOntoProperty pn -> drawPropertyName pn
    ProjectionOntoTag t -> drawTag t
    ProjectionOntoState -> withAttr todoStateAttr $ str "state"
    ProjectionOntoTimestamp tn -> drawTimestampName tn
    ProjectionOntoAncestor p' -> drawProjectionHeader p'

drawProjecteeNE :: Select -> NonEmpty Projectee -> Drawer' (NonEmpty (Widget ResourceName))
drawProjecteeNE s = traverse (drawProjectee s)

drawProjectee :: Select -> Projectee -> Drawer
drawProjectee s = \case
  ProjecteeFileProjection rf -> pure $ drawFilePathInReport rf
  ProjecteeHeaderProjection h -> pure $ withSelPointer s $ drawHeader h
  ProjecteeStateProjection ms -> pure $ maybe (str " ") drawTodoState ms
  ProjecteeTagProjection mt -> pure $ maybe (str " ") drawTag mt
  ProjecteePropertyProjection pn mpv -> pure $ maybe (str " ") (drawPropertyValue pn) mpv
  ProjecteeTimestampProjection _ mts -> maybe (pure $ str " ") drawTimestampWithPrettyRelative mts
