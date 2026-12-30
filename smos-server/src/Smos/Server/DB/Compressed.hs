{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}

module Smos.Server.DB.Compressed where

import Codec.Compression.Zstd as Zstd
import Data.ByteString
import qualified Data.ByteString as SB
import Data.Proxy
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Validity
import Data.Validity.ByteString ()
import Data.Word
import qualified Database.Esqueleto.Experimental as E
import Database.Persist
import Database.Persist.Sql
import GHC.Generics (Generic)

newtype Compressed = Compressed {unCompressed :: ByteString}
  deriving (Show, Eq, Generic)
  deriving (E.SqlString)

instance Validity Compressed

compressByteString :: Int -> ByteString -> Compressed
compressByteString level = Compressed . Zstd.compress level

-- | What zstd says went wrong, which it only says as text.
newtype DecompressionError = DecompressionErrorZstd String
  deriving (Show, Eq)

renderDecompressionError :: DecompressionError -> String
renderDecompressionError = \case
  DecompressionErrorZstd s -> s

decompressByteString :: Compressed -> Either DecompressionError ByteString
decompressByteString (Compressed bs) = case Zstd.decompress bs of
  Skip -> Right SB.empty
  Error s -> Left $ DecompressionErrorZstd s
  Decompress res -> Right res

decompressByteStringOrErrorMessage :: Compressed -> ByteString
decompressByteStringOrErrorMessage c = case decompressByteString c of
  Left err -> TE.encodeUtf8 $ T.pack $ renderDecompressionError err
  Right res -> res

compressedSize :: Compressed -> Word64
-- [allow:HsNoNarrowingConversion] A length is never negative, and every other Int fits in a Word64.
compressedSize = fromIntegral . SB.length . unCompressed

instance PersistFieldSql Compressed where
  sqlType Proxy = sqlType (Proxy :: Proxy ByteString)

instance PersistField Compressed where
  toPersistValue = toPersistValue . unCompressed
  fromPersistValue = fmap Compressed . fromPersistValue
