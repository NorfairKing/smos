{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Smos.Server.DB.CASHash
  ( CASHash (..),
    hashContents,
  )
where

import Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import Data.Validity
import Data.Validity.ByteString ()
import Database.Persist.Sql (PersistField, PersistFieldSql)
import GHC.Generics (Generic)

newtype CASHash = CASHash {unCASHash :: ByteString}
  deriving stock (Show, Eq, Generic)
  deriving newtype (PersistField, PersistFieldSql)

instance Validity CASHash

hashContents :: ByteString -> CASHash
hashContents chunk = CASHash $ SHA256.hash chunk
