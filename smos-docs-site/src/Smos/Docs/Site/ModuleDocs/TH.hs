{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

module Smos.Docs.Site.ModuleDocs.TH where

import Autodocodec
import Data.Aeson (FromJSON)
import qualified Data.Aeson as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH.Syntax

moduleDocFunc :: Text -> [(Text, ModuleOption)]
moduleDocFunc jsonText = case JSON.eitherDecode (LB.fromStrict (TE.encodeUtf8 jsonText)) of
  Left err -> error err
  Right v -> M.toList $ M.filterWithKey (\k _ -> "services.smos" `T.isPrefixOf` k) v

homeManagerModuleDocFunc :: Text -> [(Text, ModuleOption)]
homeManagerModuleDocFunc jsonText = case JSON.eitherDecode (LB.fromStrict (TE.encodeUtf8 jsonText)) of
  Left err -> error err
  Right v -> M.toList $ M.filterWithKey (\k _ -> "programs.smos" `T.isPrefixOf` k) v

data ModuleOption = ModuleOption
  { moduleOptionExample :: !(Maybe NixValue),
    moduleOptionDefault :: !(Maybe NixValue),
    moduleOptionLoc :: ![Text],
    moduleOptionType :: !Text,
    moduleOptionReadOnly :: !Bool,
    moduleOptionDescription :: !Text
  }
  deriving (Lift)
  deriving (FromJSON) via (Autodocodec ModuleOption)

-- | nixpkgs writes a description either as text or as an object with the text in it.
instance HasCodec ModuleOption where
  codec =
    let descriptionCodec :: JSONCodec Text
        descriptionCodec =
          dimapCodec (either id id) Right $
            eitherCodec (object "Description" (requiredField "text" "the text of the description")) codec
     in object "ModuleOption" $
          ModuleOption
            <$> optionalFieldOrNull "example" "an example value" .= moduleOptionExample
            <*> optionalFieldOrNull "default" "the default value" .= moduleOptionDefault
            <*> requiredField "loc" "the path of the option" .= moduleOptionLoc
            <*> requiredField "type" "the type of the option" .= moduleOptionType
            <*> requiredField "readOnly" "whether the option is read-only" .= moduleOptionReadOnly
            <*> requiredFieldWith "description" descriptionCodec "the description of the option" .= moduleOptionDescription

data NixValue = NixValue
  { nixValueType :: !Text,
    nixValueText :: !Text
  }
  deriving (Lift)

instance HasCodec NixValue where
  codec =
    object "NixValue" $
      NixValue
        <$> requiredField "_type" "the type of the value" .= nixValueType
        <*> requiredField "text" "the value as Nix code" .= nixValueText
