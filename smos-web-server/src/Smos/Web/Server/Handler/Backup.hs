{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

module Smos.Web.Server.Handler.Backup
  ( getBackupsR,
    postBackupR,
    getBackupDownloadR,
    postBackupDeleteR,
    postBackupRestoreR,
  )
where

import Control.Monad.Except
import qualified Data.ByteString.Lazy as LB
import qualified Network.HTTP.Types as Http
import Servant.Types.SourceT as Source
import Smos.Web.Server.Handler.Import
import qualified Yesod

getBackupsR :: Handler Html
getBackupsR = withLogin $ \t -> do
  now <- liftIO getCurrentTime
  status <- runClientOrErr $ clientGetUserSubscription t
  let showBackupPage = status /= SubscriptionStatusNotSubscribed
  backups <- runClientOrErr $ clientGetListBackups t
  withNavBar $ do
    token <- genToken
    $(widgetFile "backups")

postBackupR :: Handler Html
postBackupR = withLogin $ \t -> do
  errOrBackup <- runClientSafe $ clientPostBackup t
  case errOrBackup of
    Left err -> handleStandardServantErrs err $ \resp ->
      case Http.statusCode (responseStatusCode resp) of
        403 -> do
          addMessage "is-danger" "Maximum number of backups reached."
          redirect BackupsR
        402 -> do
          addMessage "is-danger" "Backup creation is a subscription feature. Subscribe to make backups."
          redirect BackupsR
        _ -> redirect BackupsR
    Right _ -> redirect BackupsR

getBackupDownloadR :: BackupUUID -> Handler TypedContent
getBackupDownloadR uuid = withLogin $ \t -> do
  archiveBytestring <- runClientOrErr $ do
    clientSource <- clientGetBackup t uuid
    -- This reads the entire archive into memory.
    -- Stream it instead when backups get too large for that, but remember that streaming was tried in 'b2badc3e80587f588d1eb6819ba673e07e7964f7' and it was a big mess.
    errOrLB <- liftIO $ runExceptT $ LB.fromChunks <$> runSourceT clientSource
    case errOrLB of
      Left err -> liftIO $ fail err
      Right lb -> pure lb
  Yesod.addHeader "Content-Disposition" "attachment; filename=\"smos-backup.zip\""
  Yesod.respond "application/zip" archiveBytestring

postBackupDeleteR :: BackupUUID -> Handler Html
postBackupDeleteR uuid = withLogin $ \t -> do
  NoContent <- runClientOrErr $ clientDeleteBackup t uuid
  redirect BackupsR

postBackupRestoreR :: BackupUUID -> Handler Html
postBackupRestoreR uuid = withLogin $ \t -> do
  NoContent <- runClientOrErr $ clientPutRestoreBackup t uuid
  redirect BackupsR

prettySize :: Word64 -> String
prettySize w =
  let d = word64ToDouble w
      kiloBytes = d / 1024
      megaBytes = kiloBytes / 1024
   in if megaBytes >= 1
        then printf "%.2f MiB" megaBytes
        else printf "%.2f KiB" kiloBytes

-- | Rounds to the nearest double, for showing sizes.
word64ToDouble :: Word64 -> Double
word64ToDouble = fromIntegral
