{-# OPTIONS_GHC -Wno-orphans #-}

module Smos.Server.DB.Gen where

import Data.GenValidity
import Data.GenValidity.ByteString ()
import Smos.Server.DB

instance GenValid CASHash where
  genValid = hashContents <$> genValid
  shrinkValid _ = [] -- Shrinking a hash gives something that is not a hash.

instance GenValid Compressed where
  genValid = compressByteString 1 <$> genValid
  shrinkValid _ = [] -- Shrinking compressed bytes gives something that does not decompress.
