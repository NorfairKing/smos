module Codec.Compression.Zstd.Extended (defaultCLevel) where

import Foreign.C.Types (CInt (..))

-- | Returns the default compression level supported by the zstd library.
foreign import ccall unsafe "ZSTD_defaultCLevel"
  c_defaultCLevel :: CInt

-- | The default compression level supported by the zstd library.
defaultCLevel :: Int
defaultCLevel = cIntToInt c_defaultCLevel

-- | Loses nothing, because a C int is at most as wide as an Int on every platform that GHC supports.
cIntToInt :: CInt -> Int
cIntToInt = fromIntegral
