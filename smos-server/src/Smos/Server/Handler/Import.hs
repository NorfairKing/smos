{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Server.Handler.Import
  ( module X,
    withUserId,
    withUsernameId,
    streamSmosFiles,
    asAdmin,
  )
where

import Conduit
import Control.Monad as X
import Control.Monad.Except as X
import Control.Monad.Logger as X
import Control.Monad.Reader as X
import qualified Data.Conduit.Combinators as C
import Data.Text as X (Text)
import qualified Data.Text as T
import Data.Time as X
import Data.UUID.Typed as X
import Database.Persist.Pagination
import Path as X
import Path.IO as X hiding (getPermissions)
import Servant.API as X hiding (Unique)
import Servant.Server as X
import Smos.API as X hiding (Unique)
import Smos.Data hiding (parseHeader)
import Smos.Directory.Archive as X
import Smos.Server.Constants as X
import Smos.Server.DB as X
import Smos.Server.Env as X
import Smos.Server.OptParse as X
import Text.Show.Pretty as X

withUserId :: AuthNCookie -> (UserId -> ServerHandler a) -> ServerHandler a
withUserId = withUsernameId . authNCookieUsername

withUsernameId :: Username -> (UserId -> ServerHandler a) -> ServerHandler a
withUsernameId username func = do
  mu <- runDB $ getBy $ UniqueUsername username
  case mu of
    Nothing -> throwError err404
    Just (Entity uid _) -> do
      logInfoN $ T.unwords ["Succesfully authenticated user", T.pack (show @Text (unUsername username))]
      now <- liftIO getCurrentTime
      runDB $ update uid [UserLastUse =. Just now]
      func uid

streamSmosFiles :: UserId -> HideArchive -> ConduitT (Path Rel File, SmosFile) Void ServerHandler r -> ServerHandler r
streamSmosFiles uid ha conduit =
  runConduit $
    runDBConduit (streamEntities [ServerFileUser ==. uid] ServerFileId (PageSize 256) Ascend (Range Nothing Nothing))
      .| parseServerFileC ha
      .| conduit

parseServerFileC :: (Monad m) => HideArchive -> ConduitT (Entity ServerFile) (Path Rel File, SmosFile) m ()
parseServerFileC ha = C.concatMap $ \(Entity _ ServerFile {..}) ->
  let filePred = case ha of
        HideArchive -> not . isProperPrefixOf [reldir|archive|]
        HideArchiveDon't -> const True
   in if filePred serverFilePath && fileExtension serverFilePath == Just ".smos"
        then case parseSmosFile serverFileContents of
          Left _ -> Nothing
          Right sf -> Just (serverFilePath, sf)
        else Nothing

asAdmin :: Username -> ServerHandler a -> ServerHandler a
asAdmin username func = do
  mAdmin <- asks serverEnvAdmin
  let isAdmin = mAdmin == Just username
  if isAdmin then func else throwError err404
