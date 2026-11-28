{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans -Wno-name-shadowing #-}

module Smos.Notify.DB
  ( module Smos.Notify.DB,
    module Database.Persist,
    module Database.Persist.Sql,
  )
where

import Data.Time
import Database.Persist
import Database.Persist.Sql
import Database.Persist.TH

-- [allow:file:TestJsonSpecPerJsonType] persistent's Template Haskell derives the JSON instances of every table's Key here from the Int64 that its BackendKey wraps, so none of their JSON is ours.
share
  [mkPersist sqlSettings, mkMigrate "notifyMigration"]
  [persistLowerCase|

SentNotification
    hash Int
    time UTCTime

    UniqueSentNotification hash -- Hash of the notification event that the notification was sent for

    deriving Show
    deriving Eq
|]
