{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Query.Formatting where

import Data.Foldable
import Data.Maybe
import qualified Data.Text as T
import Data.Time
import Data.Time.Zones
import Smos.CLI.Colour
import Smos.CLI.Formatting
import Smos.Data
import Smos.Report.Agenda
import Smos.Report.Entry
import Smos.Report.Ongoing
import Smos.Report.Projection
import Smos.Report.Stuck
import Smos.Report.Time
import Smos.Report.Waiting
import Text.Colour
import Text.Time.Pretty

showDaysSinceWithThreshold :: Time -> UTCTime -> UTCTime -> Chunk
showDaysSinceWithThreshold threshold = showDaysSince (floor $ timeNominalDiffTime threshold / nominalDay)

formatAgendaEntry :: TZ -> UTCTime -> AgendaEntry -> [Chunk]
formatAgendaEntry zone now AgendaEntry {..} =
  let d = diffDays (localDay $ utcToLocalTimeTZ zone now) (timestampDay agendaEntryTimestamp)
      func =
        if
          | d >= 0 && agendaEntryTimestampName == "DEADLINE" -> fore red
          | d == -1 && agendaEntryTimestampName == "DEADLINE" -> fore brightRed . back black
          | d >= -10 && agendaEntryTimestampName == "DEADLINE" -> fore yellow
          | d > 0 && agendaEntryTimestampName == "SCHEDULED" -> fore red
          | d == 0 && agendaEntryTimestampName == "SCHEDULED" -> fore green
          | otherwise -> id
   in [ func $ chunk $ timestampPrettyText agendaEntryTimestamp,
        func $ relativeTimestampChunk zone now agendaEntryTimestamp,
        timestampNameChunk agendaEntryTimestampName,
        mTodoStateChunk agendaEntryTodoState,
        headerChunk agendaEntryHeader,
        func $ pathChunk agendaEntryFilePath
      ]

relativeTimestampChunk :: TZ -> UTCTime -> Timestamp -> Chunk
relativeTimestampChunk zone now =
  bold
    . chunk
    . T.pack
    . \case
      TimestampDay d ->
        let ds = diffDays (localDay $ utcToLocalTimeTZ zone now) d
         in renderDaysAgoAuto $ daysAgo ds
      TimestampLocalTime lt ->
        renderTimeAgoAuto $
          timeAgo $
            diffUTCTime
              now
              (localTimeToUTCTZ zone lt)

formatWaitingEntry :: Time -> UTCTime -> WaitingEntry -> [Chunk]
formatWaitingEntry threshold now WaitingEntry {..} =
  [ pathChunk waitingEntryFilePath,
    headerChunk waitingEntryHeader,
    showDaysSinceWithThreshold (fromMaybe threshold waitingEntryThreshold) now waitingEntryTimestamp,
    maybe (chunk "") timeChunk waitingEntryThreshold
  ]

formatOngoingEntry :: TZ -> UTCTime -> OngoingEntry -> [Chunk]
formatOngoingEntry zone now OngoingEntry {..} =
  [ pathChunk ongoingEntryFilePath,
    headerChunk ongoingEntryHeader
  ]
    ++ beginEndChunks zone now ongoingEntryBeginEnd

beginEndChunks :: TZ -> UTCTime -> BeginEnd -> [Chunk]
beginEndChunks zone now = \case
  BeginEndOnlyBegin begin ->
    [ fore brown $ chunk $ timestampPrettyText begin,
      fore white $ relativeTimestampChunk zone now begin,
      "",
      "",
      "",
      ""
    ]
  BeginEndOnlyEnd end ->
    [ "",
      "",
      "",
      fore white $ relativeTimestampChunk zone now end,
      ""
    ]
  BeginEnd begin end ->
    [ fore brown $ chunk $ timestampPrettyText begin,
      fore white $ relativeTimestampChunk zone now begin,
      "-",
      fore brown $ chunk $ timestampPrettyText end,
      fore white $ relativeTimestampChunk zone now end,
      chunk $ T.pack $ beginEndPercentageString (utcToLocalTimeTZ zone now) begin end
    ]

formatStuckReportEntry :: Time -> UTCTime -> StuckReportEntry -> [Chunk]
formatStuckReportEntry threshold now StuckReportEntry {..} =
  [ pathChunk stuckReportEntryFilePath,
    mTodoStateChunk stuckReportEntryState,
    headerChunk stuckReportEntryHeader,
    maybe
      (chunk "")
      (\ts -> if ts > now then "future" else showDaysSinceWithThreshold threshold now ts)
      stuckReportEntryLatestChange
  ]

renderEntryReport :: ColourSettings -> EntryReport -> [Chunk]
renderEntryReport cc EntryReport {..} =
  formatAsBicolourTable cc $
    map renderProjectionHeader (toList entryReportHeaders)
      : map (renderProjectees . toList) entryReportCells

renderProjectionHeader :: Projection -> Chunk
renderProjectionHeader p =
  underline $
    case p of
      ProjectionOntoFile -> chunk "file"
      ProjectionOntoHeader -> chunk "header"
      ProjectionOntoProperty pn -> chunk $ unPropertyName pn
      ProjectionOntoTag t -> chunk $ unTag t
      ProjectionOntoState -> chunk "state"
      ProjectionOntoTimestamp tn -> chunk $ unTimestampName tn
      ProjectionOntoAncestor p' -> renderProjectionHeader p'

renderProjectees :: [Projectee] -> [Chunk]
renderProjectees = map projecteeChunk

projecteeChunk :: Projectee -> Chunk
projecteeChunk =
  \case
    ProjecteeFileProjection rp -> pathChunk rp
    ProjecteeHeaderProjection h -> headerChunk h
    ProjecteeStateProjection s -> mTodoStateChunk s
    ProjecteeTagProjection mt -> maybe (chunk "") tagChunk mt
    ProjecteePropertyProjection pn pv -> maybe (chunk "") (propertyValueChunk pn) pv
    ProjecteeTimestampProjection tn tv -> maybe (chunk "") (timestampChunk tn) tv

timeChunk :: Time -> Chunk
timeChunk = chunk . renderTime
