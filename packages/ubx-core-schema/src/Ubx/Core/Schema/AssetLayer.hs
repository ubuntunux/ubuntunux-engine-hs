{-# LANGUAGE LambdaCase #-}

module Ubx.Core.Schema.AssetLayer
  ( LayerKind (..)
  , AssetMount (..)
  , AssetLayerManifest (..)
  , validateLayerManifest
  , VirtualAssetIo (..)
  , inMemoryAssetIo
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..), withObject, withText, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Ubx.Core.Ids (normalizeLogicalPath)
import Ubx.Core.Schema.JsonSchema (HasJsonSchema)

data LayerKind = LayerEngine | LayerGame
  deriving stock (Eq, Ord, Show, Generic)

instance NFData LayerKind
instance HasJsonSchema LayerKind

instance ToJSON LayerKind where
  toJSON LayerEngine = "engine"
  toJSON LayerGame = "game"

instance FromJSON LayerKind where
  parseJSON = withText "LayerKind" $ \case
    "engine" -> pure LayerEngine
    "game" -> pure LayerGame
    other -> fail ("expected 'engine' or 'game', got " <> T.unpack other)

data AssetMount = AssetMount
  { amPrefix :: !Text
  , amDir :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance NFData AssetMount
instance HasJsonSchema AssetMount

instance ToJSON AssetMount where
  toJSON m =
    toJSON $
      Map.fromList [("prefix" :: Text, m.amPrefix), ("dir", m.amDir)]

instance FromJSON AssetMount where
  parseJSON = withObject "AssetMount" $ \o ->
    AssetMount <$> o .: "prefix" <*> o .: "dir"

data AssetLayerManifest = AssetLayerManifest
  { almSchemaVersion :: !Int
  , almLayerId :: !Text
  , almKind :: !LayerKind
  , almMounts :: ![AssetMount]
  , almSourceDir :: !(Maybe Text)
  , almParents :: ![Text]
  , almAllowedOverrides :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance NFData AssetLayerManifest
instance HasJsonSchema AssetLayerManifest

instance ToJSON AssetLayerManifest where
  toJSON m =
    toJSON $
      Map.fromList
        [ ("schema_version" :: Text, toJSON m.almSchemaVersion)
        , ("layer_id", toJSON m.almLayerId)
        , ("kind", toJSON m.almKind)
        , ("mounts", toJSON m.almMounts)
        , ("source_dir", toJSON m.almSourceDir)
        , ("parents", toJSON m.almParents)
        , ("allowed_overrides", toJSON m.almAllowedOverrides)
        ]

instance FromJSON AssetLayerManifest where
  parseJSON = withObject "AssetLayerManifest" $ \o ->
    AssetLayerManifest
      <$> o .: "schema_version"
      <*> o .: "layer_id"
      <*> o .: "kind"
      <*> o .: "mounts"
      <*> o .:? "source_dir"
      <*> o .:? "parents" .!= []
      <*> o .:? "allowed_overrides" .!= []

isValidIdent :: Text -> Bool
isValidIdent t = case T.uncons t of
  Nothing -> False
  Just (c0, rest) ->
    (isAsciiLower c0 || isDigit c0)
      && T.all (\c -> isAsciiLower c || isDigit c || c == '-' || c == '_') rest

validateLayerManifest :: AssetLayerManifest -> Either Text ()
validateLayerManifest m
  | m.almSchemaVersion /= 1 = Left "unsupported asset_layer schema_version (expected 1)"
  | not (isValidIdent m.almLayerId) = Left ("invalid layer_id: " <> m.almLayerId)
  | null m.almMounts = Left ("layer '" <> m.almLayerId <> "' has empty mounts")
  | not (all (isValidIdent . (.amPrefix)) m.almMounts) =
      Left ("layer '" <> m.almLayerId <> "' has invalid mount prefix")
  | otherwise =
      let prefixes = map (.amPrefix) m.almMounts
          checkOverride ovr =
            let norm = normalizeLogicalPath ovr
                firstSeg = T.takeWhile (/= '/') norm
             in if firstSeg `elem` prefixes
                  then Right ()
                  else Left ("override uses unowned prefix: " <> ovr)
       in mapM_ checkOverride m.almAllowedOverrides

-- | Read-only asset IO boundary enforced by Layer 1/2 (`ADR-007`).
data VirtualAssetIo = VirtualAssetIo
  { vioReadBytes :: Text -> IO (Either Text ByteString)
  , vioExists :: Text -> IO Bool
  , vioListFiles :: Text -> IO [Text]
  }

inMemoryAssetIo :: Map Text ByteString -> VirtualAssetIo
inMemoryAssetIo table =
  let normalized = Map.mapKeys normalizeLogicalPath table
   in VirtualAssetIo
        { vioReadBytes = \p ->
            pure $
              case Map.lookup (normalizeLogicalPath p) normalized of
                Just bs -> Right bs
                Nothing -> Left ("missing in-memory asset: " <> p)
        , vioExists = pure . (`Map.member` normalized) . normalizeLogicalPath
        , vioListFiles = \prefix ->
            let np = normalizeLogicalPath prefix
             in pure [k | k <- Map.keys normalized, np `T.isPrefixOf` k]
        }
