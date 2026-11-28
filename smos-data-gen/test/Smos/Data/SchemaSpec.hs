{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Smos.Data.SchemaSpec
  ( spec,
  )
where

import Autodocodec
import Autodocodec.Yaml.Schema
import Data.Data
import Path
import Smos.Data.Gen ()
import Smos.Data.Types
import Test.Syd
import Test.Syd.Validity.Utils

spec :: Spec
spec = do
  let yamlSchemaSpec :: forall a. (Typeable a, HasCodec a) => Path Rel File -> Spec
      yamlSchemaSpec f = do
        it (concat ["outputs the same schema as before for ", nameOf @a]) $
          pureGoldenTextFile (fromRelFile ([reldir|test_resources/yaml-schema|] </> f)) (renderColouredSchemaViaCodec @a)
  yamlSchemaSpec @Header [relfile|header.txt|]
  yamlSchemaSpec @Contents [relfile|contents.txt|]
  yamlSchemaSpec @PropertyName [relfile|property-name.txt|]
  yamlSchemaSpec @PropertyValue [relfile|property-value.txt|]
  yamlSchemaSpec @TimestampName [relfile|timestamp-name.txt|]
  yamlSchemaSpec @Timestamp [relfile|timestamp.txt|]
  yamlSchemaSpec @TodoState [relfile|todostate.txt|]
  yamlSchemaSpec @StateHistory [relfile|statehistory.txt|]
  yamlSchemaSpec @StateHistoryEntry [relfile|statehistory-entry.txt|]
  yamlSchemaSpec @Tag [relfile|tag.txt|]
  yamlSchemaSpec @LogbookEntry [relfile|logbook-entry.txt|]
  yamlSchemaSpec @Logbook [relfile|logbook.txt|]
  yamlSchemaSpec @Entry [relfile|entry.txt|]
  yamlSchemaSpec @SmosFile [relfile|smosfile.txt|]
