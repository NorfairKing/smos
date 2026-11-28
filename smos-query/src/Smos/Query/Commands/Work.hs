{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Query.Commands.Work (smosQueryWork) where

import Conduit
import qualified Data.Map as M
import qualified Data.Text as T
import Smos.Query.Commands.Import
import Smos.Report.Time
import Smos.Report.Work

smosQueryWork :: WorkSettings -> Q ()
smosQueryWork WorkSettings {..} = do
  zone <- liftIO loadLocalTZ
  now <- liftIO getCurrentTime
  mcf <- forM workSettingsContext $ \cn ->
    case M.lookup cn workSettingsContexts of
      Nothing -> dieQ $ unwords ["Context not found:", T.unpack $ unContextName cn]
      Just cf -> pure cf
  dc <- asks envDirectorySettings
  wd <- liftIO $ resolveDirWorkflowDir dc
  pd <- liftIO $ resolveDirProjectsDir dc
  let mpd = stripProperPrefix wd pd
  let wrc =
        WorkReportContext
          { workReportContextTimeZone = zone,
            workReportContextNow = now,
            workReportContextProjectsSubdir = mpd,
            workReportContextBaseFilter = workSettingsBaseFilter,
            workReportContextCurrentContext = mcf,
            workReportContextTimeProperty = workSettingsTimeProperty,
            workReportContextTime = workSettingsTime,
            workReportContextAdditionalFilter = workSettingsFilter,
            workReportContextContexts = workSettingsContexts,
            workReportContextChecks = workSettingsChecks,
            workReportContextSorter = workSettingsSorter,
            workReportContextWaitingThreshold = workSettingsWaitingThreshold,
            workReportContextStuckThreshold = workSettingsStuckThreshold
          }
  sp <- getShouldPrint
  wr <- produceWorkReport workSettingsHideArchive sp dc wrc
  cc <- asks envColourSettings
  outputChunks $
    renderWorkReport
      cc
      zone
      now
      workSettingsContexts
      workSettingsWaitingThreshold
      workSettingsStuckThreshold
      workSettingsProjection
      wr

renderWorkReport :: ColourSettings -> TZ -> UTCTime -> Map ContextName EntryFilter -> Time -> Time -> NonEmpty Projection -> WorkReport -> [Chunk]
renderWorkReport cc zone now ctxs waitingThreshold stuckThreshold ne WorkReport {..} =
  mconcat $
    concat $
      intercalate [spacer] $
        filter
          (not . null)
          [ unlessNull
              workReportNextBegin
              [ sectionHeading "Next meeting",
                [formatAsBicolourTable cc $ maybe [] ((: []) . formatAgendaEntry zone now) workReportNextBegin]
              ],
            unlessNull
              ctxs
              $ unlessNull
                workReportEntriesWithoutContext
                [ warningHeading
                    "Entries without context",
                  [entryTable workReportEntriesWithoutContext]
                ],
            unlessNull
              workReportCheckViolations
              ( flip concatMap (M.toList workReportCheckViolations) $
                  \(f, violations) ->
                    unlessNull violations [warningHeading (T.pack (concat ["Check violation for ", T.unpack (renderFilter f)])), [entryTable violations]]
              ),
            unlessNull
              workReportOngoingEntries
              [ sectionHeading "Ongoing",
                [ongoingTable]
              ],
            unlessNull
              workReportAgendaEntries
              [ sectionHeading "Upcoming",
                [agendaTable]
              ],
            unlessNull
              workReportOverdueWaiting
              [ warningHeading "Overdue Waiting Entries",
                [waitingTable]
              ],
            unlessNull
              workReportOverdueStuck
              [ warningHeading "Overdue Stuck Projects",
                [stuckTable]
              ],
            unlessNull
              workReportLimboProjects
              [ warningHeading "Projects without a next action",
                [limboTable]
              ],
            unlessNull
              workReportResultEntries
              [ sectionHeading "Next actions",
                [entryTable workReportResultEntries]
              ]
          ]
  where
    unlessNull l r =
      if null l
        then []
        else r
    sectionHeading t = heading $ underline $ fore white $ chunk t
    warningHeading t = heading $ underline $ fore red $ chunk (T.pack (concat ["WARNING: ", T.unpack t]))
    heading c = [formatAsBicolourTable cc [[c]]]
    spacer = [formatAsBicolourTable cc [[chunk " "]]]
    entryTable = renderEntryReport cc . makeEntryReport ne
    agendaTable = formatAsBicolourTable cc $ map (formatAgendaEntry zone now) workReportAgendaEntries
    ongoingTable = formatAsBicolourTable cc $ map (formatOngoingEntry zone now) workReportOngoingEntries
    waitingTable = formatAsBicolourTable cc $ map (formatWaitingEntry waitingThreshold now) workReportOverdueWaiting
    stuckTable = formatAsBicolourTable cc $ map (formatStuckReportEntry stuckThreshold now) workReportOverdueStuck
    limboTable = formatAsBicolourTable cc $ map ((: []) . pathChunk) workReportLimboProjects
