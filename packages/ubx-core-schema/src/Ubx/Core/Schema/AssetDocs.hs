-- | Runtime JSON readers for `.scene`, `.matinst`, `.model`, and `.fx` (`ASSET_FORMAT_SPEC.md`, `Phase 7-B`).
module Ubx.Core.Schema.AssetDocs
  ( SceneActorRef (..)
  , SceneLightRef (..)
  , SceneDoc (..)
  , MaterialInstanceDoc (..)
  , ModelSocketRef (..)
  , ModelColliderRef (..)
  , ModelDoc (..)
  , FxEmitterDoc (..)
  , FxDoc (..)
  , parseSceneDoc
  , parseMaterialInstanceDoc
  , parseModelDoc
  , parseFxDoc
  , loadSceneDocViaVfs
  , loadMaterialInstanceViaVfs
  , loadModelDocViaVfs
  , loadFxDocViaVfs
  , loadHeightFieldViaVfs
  )
where

import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec3 (..), Vec4 (..))
import Ubx.Core.Schema.AssetLayer (VirtualAssetIo (..))
import Ubx.Core.Schema.Formats (HeightField)

data SceneActorRef = SceneActorRef
  { sarId :: !Text
  , sarMeshPath :: !Text
  , sarMaterialPath :: !Text
  , sarPosition :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SceneActorRef where
  parseJSON = withObject "SceneActorRef" $ \o -> do
    aid <- o .: "id"
    mp <- o .: "mesh_path"
    matp <- o .:? "material_path" .!= "assets/material_instances/engine/default_lit.matinst"
    tr <- o .:? "transform" .!= [0.0, 0.0, 0.0 :: Float]
    let pos = case tr of
          (x : y : z : _) -> Vec3 x y z
          _ -> Vec3 0 0 0
    pure (SceneActorRef aid mp matp pos)

data SceneLightRef = SceneLightRef
  { slrName :: !Text
  , slrKind :: !Text
  , slrColorRgb :: !Vec3
  , slrIntensity :: !Float
  , slrDirection :: !(Maybe Vec3)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SceneLightRef where
  parseJSON = withObject "SceneLightRef" $ \o -> do
    nm <- o .: "name"
    kd <- o .:? "kind" .!= "directional"
    colL <- o .:? "color_rgb" .!= [1.0, 1.0, 1.0 :: Float]
    let col = case colL of
          (r : g : b : _) -> Vec3 r g b
          _ -> Vec3 1 1 1
    inten <- o .:? "intensity" .!= 1.0
    mDirL <- o .:? "direction"
    let mDir = case mDirL of
          Just (x : y : z : _) -> Just (Vec3 x y z)
          _ -> Nothing
    pure (SceneLightRef nm kd col inten mDir)

data SceneDoc = SceneDoc
  { sdSceneId :: !Text
  , sdHfieldPath :: !(Maybe Text)
  , sdActors :: ![SceneActorRef]
  , sdLights :: ![SceneLightRef]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SceneDoc where
  parseJSON = withObject "SceneDoc" $ \o ->
    SceneDoc
      <$> o .: "scene_id"
      <*> o .:? "hfield_path"
      <*> o .:? "actors" .!= []
      <*> o .:? "lights" .!= []

data MaterialInstanceDoc = MaterialInstanceDoc
  { midShader :: !Text
  , midAlbedoTexture :: !(Maybe Text)
  , midBaseColor :: !Vec4
  , midRoughness :: !Float
  , midMetallic :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON MaterialInstanceDoc where
  parseJSON = withObject "MaterialInstanceDoc" $ \o -> do
    sh <- o .:? "shader" .!= "static_pbr"
    tex <- o .:? "albedo_texture"
    colList <- o .:? "base_color_factor" .!= [1.0, 1.0, 1.0, 1.0 :: Float]
    let col = case colList of
          (r : g : b : a : _) -> Vec4 r g b a
          _ -> Vec4 1 1 1 1
    rgh <- o .:? "roughness" .!= 0.5
    met <- o .:? "metallic" .!= 0.2
    pure (MaterialInstanceDoc sh tex col rgh met)

data ModelSocketRef = ModelSocketRef
  { msrName :: !Text
  , msrBone :: !Text
  , msrOffset :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModelSocketRef where
  parseJSON = withObject "ModelSocketRef" $ \o -> do
    nm <- o .: "name"
    bn <- o .: "bone"
    offL <- o .:? "offset" .!= [0.0, 0.0, 0.0 :: Float]
    let off = case offL of
          (x : y : z : _) -> Vec3 x y z
          _ -> Vec3 0 0 0
    pure (ModelSocketRef nm bn off)

data ModelColliderRef = ModelColliderRef
  { mcrShape :: !Text
  , mcrRadius :: !Float
  , mcrHeight :: !Float
  , mcrLayer :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModelColliderRef where
  parseJSON = withObject "ModelColliderRef" $ \o ->
    ModelColliderRef
      <$> o .: "shape"
      <*> o .:? "radius" .!= 0.0
      <*> o .:? "height" .!= 0.0
      <*> o .:? "layer" .!= ""

data ModelDoc = ModelDoc
  { mdName :: !Text
  , mdMeshPath :: !Text
  , mdGameDataArchetypeId :: !(Maybe Text)
  , mdMaterialPaths :: ![Text]
  , mdColliders :: ![ModelColliderRef]
  , mdSockets :: ![ModelSocketRef]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModelDoc where
  parseJSON = withObject "ModelDoc" $ \o -> do
    nm <- o .: "name"
    mp <- o .: "mesh_path"
    arch <- o .:? "game_data_archetype_id"
    slots <- o .:? "material_slots" .!= ([] :: [MatSlotHelper])
    cols <- o .:? "colliders" .!= []
    socks <- o .:? "sockets" .!= []
    pure (ModelDoc nm mp arch [s.mshPath | s <- slots] cols socks)

newtype MatSlotHelper = MatSlotHelper {mshPath :: Text}
instance FromJSON MatSlotHelper where
  parseJSON = withObject "MatSlot" $ \o -> MatSlotHelper <$> o .: "material_path"

data FxEmitterDoc = FxEmitterDoc
  { fedRatePerSec :: !Float
  , fedBurstCount :: !Int
  , fedLifetimeSec :: !Float
  , fedEmissiveIntensity :: !Float
  , fedAudioBankRef :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON FxEmitterDoc where
  parseJSON = withObject "FxEmitterDoc" $ \o ->
    FxEmitterDoc
      <$> o .:? "rate_per_sec" .!= 12.0
      <*> o .:? "burst_count" .!= 16
      <*> o .:? "lifetime_sec" .!= 1.0
      <*> o .:? "emissive_intensity" .!= 1.5
      <*> o .:? "audio_bank_ref"

data FxDoc = FxDoc
  { fdFxId :: !Text
  , fdEmitter :: !FxEmitterDoc
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON FxDoc where
  parseJSON = withObject "FxDoc" $ \o ->
    FxDoc <$> o .: "fx_id" <*> o .: "emitter"

parseJsonBytes :: FromJSON a => ByteString -> Either Text a
parseJsonBytes bs = either (Left . T.pack) Right (eitherDecodeStrict' bs)

parseSceneDoc :: ByteString -> Either Text SceneDoc
parseSceneDoc = parseJsonBytes

parseMaterialInstanceDoc :: ByteString -> Either Text MaterialInstanceDoc
parseMaterialInstanceDoc = parseJsonBytes

parseModelDoc :: ByteString -> Either Text ModelDoc
parseModelDoc = parseJsonBytes

parseFxDoc :: ByteString -> Either Text FxDoc
parseFxDoc = parseJsonBytes

loadJsonViaVfs :: FromJSON a => VirtualAssetIo -> Text -> IO (Either Text a)
loadJsonViaVfs vfs path = do
  eBytes <- vfs.vioReadBytes path
  pure $ case eBytes of
    Left err -> Left err
    Right bs -> either (Left . T.pack) Right (eitherDecodeStrict' bs)

loadSceneDocViaVfs :: VirtualAssetIo -> Text -> IO (Either Text SceneDoc)
loadSceneDocViaVfs = loadJsonViaVfs

loadMaterialInstanceViaVfs :: VirtualAssetIo -> Text -> IO (Either Text MaterialInstanceDoc)
loadMaterialInstanceViaVfs = loadJsonViaVfs

loadModelDocViaVfs :: VirtualAssetIo -> Text -> IO (Either Text ModelDoc)
loadModelDocViaVfs = loadJsonViaVfs

loadFxDocViaVfs :: VirtualAssetIo -> Text -> IO (Either Text FxDoc)
loadFxDocViaVfs = loadJsonViaVfs

loadHeightFieldViaVfs :: VirtualAssetIo -> Text -> IO (Either Text HeightField)
loadHeightFieldViaVfs = loadJsonViaVfs
