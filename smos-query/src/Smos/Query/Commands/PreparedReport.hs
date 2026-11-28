{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Smos.Query.Commands.PreparedReport
  ( smosQueryPreparedReport,
  )
where

import Conduit
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Smos.Query.Commands.Entry
import Smos.Query.Commands.Import
import Smos.Report.Report

smosQueryPreparedReport :: PreparedReportSettings -> Q ()
smosQueryPreparedReport PreparedReportSettings {..} =
  case preparedReportSettingsName of
    Nothing -> liftIO $ T.putStrLn $ availableReportsReport preparedReportSettingsAvailableReports
    Just reportName ->
      case M.lookup reportName preparedReportSettingsAvailableReports of
        Nothing -> dieQ $ concat ["No such prepared report configured: ", T.unpack reportName]
        Just PreparedReport {..} ->
          smosQueryEntry
            EntrySettings
              { entrySettingsFilter = preparedReportPerparedReportFilter,
                entrySettingsProjection = fromMaybe defaultProjection preparedReportPerparedReportProjection,
                entrySettingsSorter = preparedReportSorter,
                entrySettingsHideArchive = fromMaybe HideArchive preparedReportHideArchive,
                entrySettingsOutputFormat = preparedReportSettingsOutputFormat
              }

availableReportsReport :: Map Text PreparedReport -> Text
availableReportsReport m =
  if M.null m
    then "No reports configured."
    else
      T.intercalate "\n" $
        "Available reports:"
          : map
            ( \(n, PreparedReport {..}) ->
                T.unwords [T.pack (concat [T.unpack n, ":"]), fromMaybe "No description" preparedReportDescription]
            )
            (M.toList m)
