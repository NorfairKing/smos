{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Smos.Server.Serve where

import Codec.Compression.Zstd.Extended as Zstd (defaultCLevel)
import Control.Monad.Logger
import Control.Monad.Reader
import Data.Function
import Data.Proxy
import qualified Data.Text as T
import Database.Persist.Sqlite as DB
import Lens.Micro
import Looper
import Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Network.Wai.Middleware.RequestLogger
import Path
import Path.IO
import Servant.API.Generic
import Servant.Auth.Server as Auth
import Servant.Server as Servant
import Servant.Server.Generic
import Smos.API
import Smos.CLI.Logging
import Smos.Report.Time (nominalDiffTimeToDouble)
import Smos.Server.Constants
import Smos.Server.Handler
import Smos.Server.Looper
import qualified System.Metrics.Prometheus.Concurrent.Registry as Registry
import System.Metrics.Prometheus.GHC.Stats as Prometheus (sampleGhcStats)
import System.Metrics.Prometheus.Wai.Middleware as Prometheus
import Text.Printf
import UnliftIO hiding (Handler)

serveSmosServer :: Settings -> IO ()
serveSmosServer ss@Settings {..} = do
  ensureDir $ parent settingsDatabaseFile
  runFilteredLogger settingsLogLevel $
    DB.withSqlitePoolInfo (DB.mkSqliteConnectionInfo (T.pack $ fromAbsFile settingsDatabaseFile) & DB.fkEnabled .~ False) 1 $ \pool -> do
      logDebugN $ T.pack $ ppShow @Settings ss
      flip DB.runSqlPool pool $ completeServerMigration False
      let compressionLevel =
            if development
              then 1 -- As fast as possible
              else Zstd.defaultCLevel -- rather slower
      logFunc <- askLoggerIO
      let runTheServer = do
            liftIO $ do
              priceVar <- newEmptyMVar
              let env =
                    ServerEnv
                      { serverEnvServerUUID = settingsUUID,
                        serverEnvConnection = pool,
                        serverEnvCookieSettings = defaultCookieSettings,
                        serverEnvJWTSettings = defaultJWTSettings settingSigningKey,
                        serverEnvPasswordDifficulty =
                          if development
                            then 4 -- As fast as possible
                            else 10, -- Rather slower
                        serverEnvLogFunc = logFunc,
                        serverEnvCompressionLevel = compressionLevel,
                        serverEnvMaxBackupSizePerUser = settingsMaxBackupSizePerUser,
                        serverEnvAdmin = settingsAdmin,
                        serverEnvBookingEmailAddress = settingsBookingEmailAddress,
                        serverEnvPriceCache = priceVar,
                        serverEnvMonetisationSettings = settingsMonetisationSettings
                      }
              loggingMiddleware <-
                liftIO $
                  mkRequestLogger
                    defaultRequestLoggerSettings
                      { destination = Callback $ \str ->
                          logFunc defaultLoc "warp" LevelInfo str,
                        outputFormat =
                          if development
                            then Detailed True
                            else Apache FromSocket
                      }
              registry <- liftIO Registry.new
              waiMetrics <- liftIO $ registerWaiMetrics mempty registry
              metricsEndpoint <-
                metricsEndpointMiddleware $
                  Prometheus.withLastSecondSamples (sampleGhcStats mempty) $
                    defaultMetricsEndpoint registry
              let middlewares =
                    metricsEndpoint
                      . instrumentWaiMiddleware waiMetrics
                      . loggingMiddleware

              Warp.run settingsPort $ middlewares $ makeServerApp env
      let runTheLoopers = do
            let looperEnv =
                  LooperEnv
                    { looperEnvConnection = pool,
                      looperEnvCompressionLevel = compressionLevel,
                      looperEnvMaxBackupsPerPeriodPerUser = settingsMaxBackupsPerPeriodPerUser
                    }
            let looperRunner LooperDef {..} = do
                  logInfoNS looperDefName "Starting"
                  begin <- liftIO getCurrentTime
                  looperDefFunc
                  end <- liftIO getCurrentTime
                  logInfoNS looperDefName $ T.pack (printf "Done, took %.2f seconds" (nominalDiffTimeToDouble (diffUTCTime end begin)))
            flip runReaderT looperEnv $
              runLoopersIgnoreOverrun
                looperRunner
                [ mkLooperDef "auto-backup" settingsAutoBackupLooperSettings runAutoBackupLooper,
                  mkLooperDef "backup-garbage-collector" settingsBackupGarbageCollectionLooperSettings runBackupGarbageCollectorLooper
                ]
      concurrently_ runTheServer runTheLoopers

makeServerApp :: ServerEnv -> Wai.Application
makeServerApp env =
  let cfg = serverEnvCookieSettings env :. serverEnvJWTSettings env :. EmptyContext
   in Servant.serveWithContext smosAPI cfg (smosBaseServantServer env)

{-# ANN smosBaseServantServer ("NOCOVER" :: String) #-}
smosBaseServantServer :: ServerEnv -> Server SmosAPI
smosBaseServantServer env =
  let runServerHandler :: ServerHandler a -> Handler a
      runServerHandler func = runLoggingT (runReaderT func env) (serverEnvLogFunc env)
   in hoistServerWithContext
        smosAPI
        (Proxy :: Proxy '[CookieSettings, JWTSettings])
        runServerHandler
        smosServantServer

smosServantServer :: ServerT SmosAPI ServerHandler
smosServantServer = toServant smosServerRecord

smosServerRecord :: APIRoutes (AsServerT ServerHandler)
smosServerRecord =
  APIRoutes
    { apiRoutesUnprotectedRoutes = toServant syncServerUnprotectedRoutes,
      apiRoutesProtectedRoutes = toServant syncServerProtectedRoutes,
      apiRoutesAdminRoutes = toServant syncServerAdminRoutes
    }

syncServerUnprotectedRoutes :: UnprotectedRoutes (AsServerT ServerHandler)
syncServerUnprotectedRoutes =
  UnprotectedRoutes
    { unprotectedRoutesGetApiVersion = serveGetApiVersion,
      unprotectedRoutesGetMonetisation = serveGetMonetisation,
      unprotectedRoutesPostRegister = servePostRegister,
      unprotectedRoutesPostLogin = servePostLogin,
      unprotectedRoutesPostStripeHook = servePostStripeHook,
      unprotectedRoutesGetBookingSettings = serveGetBookingSettings,
      unprotectedRoutesGetBookingSlots = serveGetBookingSlots,
      unprotectedRoutesPostBooking = servePostBooking
    }

syncServerProtectedRoutes :: ProtectedRoutes (AsServerT ServerHandler)
syncServerProtectedRoutes =
  ProtectedRoutes
    { protectedRoutesGetUserPermissions = withAuthResult serveGetUserPermissions,
      protectedRoutesGetUserSubscription = withAuthResult serveGetUserSubscription,
      protectedRoutesPostInitiateStripeCheckoutSession = withAuthResult servePostInitiateStripeCheckoutSession,
      protectedRoutesDeleteUser = withAuthResult serveDeleteUser,
      protectedRoutesPostSync = withAuthResult servePostSync,
      protectedRoutesGetListBackups = withAuthResult serveGetListBackups,
      protectedRoutesPostBackup = withAuthResult servePostBackup,
      protectedRoutesGetBackup = withAuthResult serveGetBackup,
      protectedRoutesPutRestoreBackup = withAuthResult servePutRestoreBackup,
      protectedRoutesDeleteBackup = withAuthResult serveDeleteBackup,
      protectedRoutesGetListSmosFiles = withAuthResult serveGetListSmosFiles,
      protectedRoutesGetSmosFile = withAuthResult serveGetSmosFile,
      protectedRoutesPutSmosFile = withAuthResult servePutSmosFile,
      protectedRoutesDeleteSmosFile = withAuthResult serveDeleteSmosFile,
      protectedRoutesReportRoutes = toServant serverReportRoutes
    }

serverReportRoutes :: ReportRoutes (AsServerT ServerHandler)
serverReportRoutes =
  ReportRoutes
    { reportRoutesGetNextActionReport = withAuthResult serveGetNextActionReport,
      reportRoutesGetAgendaReport = withAuthResult serveGetAgendaReport
    }

syncServerAdminRoutes :: AdminRoutes (AsServerT ServerHandler)
syncServerAdminRoutes =
  AdminRoutes
    { adminRoutesPostMigrateFiles = withAuthResult servePostMigrateFiles,
      adminRoutesGetUsers = withAuthResult serveGetUsers,
      adminRoutesGetUser = withAuthResult serveGetUser,
      adminRoutesPutUserSubscription = withAuthResult servePutUserSubscription
    }

withAuthResult :: (ThrowAll a) => (AuthNCookie -> a) -> (AuthResult AuthNCookie -> a)
withAuthResult func =
  \case
    Authenticated ac -> func ac
    _ -> throwAll err401
