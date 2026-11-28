{-# LANGUAGE RecordWildCards #-}

module Smos.Query.Commands.Entry
  ( smosQueryEntry,
  )
where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import qualified Data.Yaml.Builder as Yaml
import Smos.Query.Commands.Import

smosQueryEntry :: EntrySettings -> Q ()
smosQueryEntry EntrySettings {..} = do
  dc <- asks envDirectorySettings
  sp <- getShouldPrint
  report <- produceEntryReport entrySettingsFilter entrySettingsHideArchive sp entrySettingsProjection entrySettingsSorter dc
  out <- asks envOutputHandle
  case entrySettingsOutputFormat of
    OutputFormatPretty -> do
      colourSettings <- asks envColourSettings
      outputChunks $ renderEntryReport colourSettings report
    OutputFormatYaml -> liftIO $ SB.hPutStr out $ Yaml.toByteString report
    OutputFormatJSON -> liftIO $ LB.hPutStr out $ JSON.encode report
    OutputFormatJSONPretty -> liftIO $ LB.hPutStr out $ JSON.encodePretty report
