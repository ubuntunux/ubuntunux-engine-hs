-- | Version-tolerant atomic JSON persistence for saves & user options (`Phase 9-C`).
-- Tolerates missing fields, unknown enum strings, and preserves unrecognized future
-- JSON keys across roundtrips, wrapped in a BLAKE3 integrity envelope.
module Ubx.Runtime.Persistence
  ( OptionsUpscalerMode (..)
  , SaveDifficulty (..)
  , GraphicsOptionsConfig (..)
  , defaultGraphicsOptionsConfig
  , UserOptionsConfig (..)
  , defaultUserOptionsConfig
  , GenericSaveState (..)
  , defaultGenericSaveState
  , SaveEnvelope (..)
  , SaveWriteReport (..)
  , SaveLoadResult (..)
  , canonicalJsonBytes
  , computePayloadBlake3
  , parseSaveTolerant
  , parseOptionsTolerant
  , PersistenceStore (..)
  , newPersistenceStore
  , saveAtomic
  , loadTolerant
  )
where

import Control.Exception (SomeException, try)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecodeStrict'
  , encode
  , object
  , withObject
  , withText
  , (.!=)
  , (.:?)
  , (.=)
  )
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (replaceExtension, takeDirectory, (</>))
import Ubx.Core.Ids (blake3Hex)

data OptionsUpscalerMode
  = UpscalerNative
  | UpscalerTaauRcas
  | UpscalerUnknown
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON OptionsUpscalerMode where
  toJSON UpscalerNative = toJSON ("native" :: Text)
  toJSON UpscalerTaauRcas = toJSON ("taau_rcas" :: Text)
  toJSON UpscalerUnknown = toJSON ("unknown" :: Text)

instance FromJSON OptionsUpscalerMode where
  parseJSON = withText "OptionsUpscalerMode" $ \t -> pure $ case T.toLower t of
    "native" -> UpscalerNative
    "taau_rcas" -> UpscalerTaauRcas
    _ -> UpscalerUnknown

data SaveDifficulty
  = DiffStory
  | DiffStandard
  | DiffHard
  | DiffUnknown
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON SaveDifficulty where
  toJSON DiffStory = toJSON ("story" :: Text)
  toJSON DiffStandard = toJSON ("standard" :: Text)
  toJSON DiffHard = toJSON ("hard" :: Text)
  toJSON DiffUnknown = toJSON ("unknown" :: Text)

instance FromJSON SaveDifficulty where
  parseJSON = withText "SaveDifficulty" $ \t -> pure $ case T.toLower t of
    "story" -> DiffStory
    "standard" -> DiffStandard
    "hard" -> DiffHard
    _ -> DiffUnknown

data GraphicsOptionsConfig = GraphicsOptionsConfig
  { gocQualityPreset :: !Text
  , gocEnablePcss :: !Bool
  , gocEnableDpsm :: !Bool
  , gocEnableOcean :: !Bool
  , gocEnableClouds :: !Bool
  , gocEnableVolumetricFog :: !Bool
  , gocEnableGtao :: !Bool
  , gocEnableSsr :: !Bool
  , gocEnableSsgi :: !Bool
  , gocEnableBloom :: !Bool
  , gocEnableDof :: !Bool
  , gocEnableMotionBlur :: !Bool
  , gocEnableOutline :: !Bool
  , gocEnableRetro16Bit :: !Bool
  , gocTonemap :: !Text
  , gocLutPreset :: !Text
  , gocWindowMode :: !Text
  , gocMonitorIndex :: !(Maybe Int)
  , gocExposure :: !Float
  , gocHalfLambert :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultGraphicsOptionsConfig :: GraphicsOptionsConfig
defaultGraphicsOptionsConfig =
  GraphicsOptionsConfig
    "ultra"
    True
    True
    True
    True
    True
    True
    True
    True
    True
    True
    True
    False
    False
    "agx_punchy"
    "neutral"
    "borderless"
    Nothing
    0.90
    True

instance ToJSON GraphicsOptionsConfig where
  toJSON g =
    object
      [ "quality_preset" .= g.gocQualityPreset
      , "enable_pcss" .= g.gocEnablePcss
      , "enable_dpsm" .= g.gocEnableDpsm
      , "enable_ocean" .= g.gocEnableOcean
      , "enable_clouds" .= g.gocEnableClouds
      , "enable_volumetric_fog" .= g.gocEnableVolumetricFog
      , "enable_gtao" .= g.gocEnableGtao
      , "enable_ssr" .= g.gocEnableSsr
      , "enable_ssgi" .= g.gocEnableSsgi
      , "enable_bloom" .= g.gocEnableBloom
      , "enable_dof" .= g.gocEnableDof
      , "enable_motion_blur" .= g.gocEnableMotionBlur
      , "enable_outline" .= g.gocEnableOutline
      , "enable_retro_16bit" .= g.gocEnableRetro16Bit
      , "tonemap" .= g.gocTonemap
      , "lut_preset" .= g.gocLutPreset
      , "window_mode" .= g.gocWindowMode
      , "monitor_index" .= g.gocMonitorIndex
      , "exposure" .= g.gocExposure
      , "half_lambert" .= g.gocHalfLambert
      ]

instance FromJSON GraphicsOptionsConfig where
  parseJSON = withObject "GraphicsOptionsConfig" $ \o ->
    GraphicsOptionsConfig
      <$> o .:? "quality_preset" .!= "ultra"
      <*> o .:? "enable_pcss" .!= True
      <*> o .:? "enable_dpsm" .!= True
      <*> o .:? "enable_ocean" .!= True
      <*> o .:? "enable_clouds" .!= True
      <*> o .:? "enable_volumetric_fog" .!= True
      <*> o .:? "enable_gtao" .!= True
      <*> o .:? "enable_ssr" .!= True
      <*> o .:? "enable_ssgi" .!= True
      <*> o .:? "enable_bloom" .!= True
      <*> o .:? "enable_dof" .!= True
      <*> o .:? "enable_motion_blur" .!= True
      <*> o .:? "enable_outline" .!= False
      <*> o .:? "enable_retro_16bit" .!= False
      <*> o .:? "tonemap" .!= "agx_punchy"
      <*> o .:? "lut_preset" .!= "neutral"
      <*> o .:? "window_mode" .!= "borderless"
      <*> o .:? "monitor_index"
      <*> o .:? "exposure" .!= 0.90
      <*> o .:? "half_lambert" .!= True

extractUnknowns :: Set Text -> KM.KeyMap Value -> Map Text Value
extractUnknowns known =
  KM.foldrWithKey
    (\k v acc -> let kt = AK.toText k in if Set.member kt known then acc else Map.insert kt v acc)
    Map.empty

mergeUnknowns :: Map Text Value -> Value -> Value
mergeUnknowns unk (Object km) =
  Object (Map.foldrWithKey (KM.insert . AK.fromText) km unk)
mergeUnknowns _ v = v

data UserOptionsConfig = UserOptionsConfig
  { uocLocale :: !Text
  , uocMasterVolume :: !Float
  , uocSfxVolume :: !Float
  , uocMusicVolume :: !Float
  , uocUiVolume :: !Float
  , uocMouseSensitivity :: !Float
  , uocRenderScale :: !Float
  , uocUpscalerMode :: !OptionsUpscalerMode
  , uocVsync :: !Bool
  , uocWindowWidth :: !Word32
  , uocWindowHeight :: !Word32
  , uocGraphics :: !GraphicsOptionsConfig
  , uocUnknownFields :: !(Map Text Value)
  }
  deriving stock (Eq, Show, Generic)

defaultUserOptionsConfig :: UserOptionsConfig
defaultUserOptionsConfig =
  UserOptionsConfig
    "ko"
    0.8
    0.8
    0.65
    0.8
    0.0025
    1.0
    UpscalerTaauRcas
    False
    1920
    1080
    defaultGraphicsOptionsConfig
    Map.empty

optionKnownKeys :: Set Text
optionKnownKeys =
  Set.fromList
    [ "locale"
    , "master_volume"
    , "sfx_volume"
    , "music_volume"
    , "ui_volume"
    , "mouse_sensitivity"
    , "render_scale"
    , "upscaler_mode"
    , "vsync"
    , "window_width"
    , "window_height"
    , "graphics"
    ]

instance ToJSON UserOptionsConfig where
  toJSON u =
    mergeUnknowns u.uocUnknownFields $
      object
        [ "locale" .= u.uocLocale
        , "master_volume" .= u.uocMasterVolume
        , "sfx_volume" .= u.uocSfxVolume
        , "music_volume" .= u.uocMusicVolume
        , "ui_volume" .= u.uocUiVolume
        , "mouse_sensitivity" .= u.uocMouseSensitivity
        , "render_scale" .= u.uocRenderScale
        , "upscaler_mode" .= u.uocUpscalerMode
        , "vsync" .= u.uocVsync
        , "window_width" .= u.uocWindowWidth
        , "window_height" .= u.uocWindowHeight
        , "graphics" .= u.uocGraphics
        ]

instance FromJSON UserOptionsConfig where
  parseJSON = withObject "UserOptionsConfig" $ \o ->
    UserOptionsConfig
      <$> o .:? "locale" .!= "ko"
      <*> o .:? "master_volume" .!= 0.8
      <*> o .:? "sfx_volume" .!= 0.8
      <*> o .:? "music_volume" .!= 0.65
      <*> o .:? "ui_volume" .!= 0.8
      <*> o .:? "mouse_sensitivity" .!= 0.0025
      <*> o .:? "render_scale" .!= 0.67
      <*> o .:? "upscaler_mode" .!= UpscalerTaauRcas
      <*> o .:? "vsync" .!= True
      <*> o .:? "window_width" .!= 1280
      <*> o .:? "window_height" .!= 720
      <*> o .:? "graphics" .!= defaultGraphicsOptionsConfig
      <*> pure (extractUnknowns optionKnownKeys o)

data GenericSaveState = GenericSaveState
  { gssSlotName :: !Text
  , gssScenePath :: !Text
  , gssPlayerPosition :: !(Float, Float, Float)
  , gssPlayerYawRad :: !Float
  , gssFlags :: !(Map Text Bool)
  , gssCounters :: !(Map Text Int64)
  , gssDifficulty :: !SaveDifficulty
  , gssInventoryTags :: ![Text]
  , gssUnknownFields :: !(Map Text Value)
  }
  deriving stock (Eq, Show, Generic)

defaultGenericSaveState :: GenericSaveState
defaultGenericSaveState =
  GenericSaveState "" "" (0, 0, 0) 0 Map.empty Map.empty DiffStandard [] Map.empty

saveKnownKeys :: Set Text
saveKnownKeys =
  Set.fromList
    [ "slot_name"
    , "scene_path"
    , "player_position"
    , "player_yaw_rad"
    , "flags"
    , "counters"
    , "difficulty"
    , "inventory_tags"
    ]

instance ToJSON GenericSaveState where
  toJSON s =
    let (px, py, pz) = s.gssPlayerPosition
     in mergeUnknowns s.gssUnknownFields $
          object
            [ "slot_name" .= s.gssSlotName
            , "scene_path" .= s.gssScenePath
            , "player_position" .= [px, py, pz]
            , "player_yaw_rad" .= s.gssPlayerYawRad
            , "flags" .= s.gssFlags
            , "counters" .= s.gssCounters
            , "difficulty" .= s.gssDifficulty
            , "inventory_tags" .= s.gssInventoryTags
            ]

instance FromJSON GenericSaveState where
  parseJSON = withObject "GenericSaveState" $ \o -> do
    posL <- o .:? "player_position" .!= ([0, 0, 0] :: [Float])
    let pos = case posL of
          [x, y, z] -> (x, y, z)
          _ -> (0, 0, 0)
    GenericSaveState
      <$> o .:? "slot_name" .!= ""
      <*> o .:? "scene_path" .!= ""
      <*> pure pos
      <*> o .:? "player_yaw_rad" .!= 0.0
      <*> o .:? "flags" .!= Map.empty
      <*> o .:? "counters" .!= Map.empty
      <*> o .:? "difficulty" .!= DiffStandard
      <*> o .:? "inventory_tags" .!= []
      <*> pure (extractUnknowns saveKnownKeys o)

data SaveEnvelope a = SaveEnvelope
  { seSchemaVersion :: !Word32
  , seGameId :: !Text
  , seSavedTick :: !Word64
  , seChecksumBlake3 :: !Text
  , sePayload :: !a
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON a => ToJSON (SaveEnvelope a) where
  toJSON e =
    object
      [ "schema_version" .= e.seSchemaVersion
      , "game_id" .= e.seGameId
      , "saved_tick" .= e.seSavedTick
      , "checksum_blake3" .= e.seChecksumBlake3
      , "payload" .= e.sePayload
      ]

instance FromJSON a => FromJSON (SaveEnvelope a) where
  parseJSON = withObject "SaveEnvelope" $ \o ->
    SaveEnvelope
      <$> o .:? "schema_version" .!= 1
      <*> o .:? "game_id" .!= ""
      <*> o .:? "saved_tick" .!= 0
      <*> o .:? "checksum_blake3" .!= ""
      <*> o .:? "payload" .!= error "missing payload"

data SaveWriteReport = SaveWriteReport
  { swrPath :: !FilePath
  , swrBytesWritten :: !Int
  , swrChecksumBlake3 :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SaveWriteReport

data SaveLoadResult a = SaveLoadResult
  { slrEnvelope :: !(SaveEnvelope a)
  , slrChecksumValid :: !Bool
  }
  deriving stock (Eq, Show)

-- | Deterministically canonicalizes JSON object keys before serialization.
canonicalizeVal :: Value -> Value
canonicalizeVal (Object km) =
  Object (KM.fromList (sortOn (AK.toText . fst) [(k, canonicalizeVal v) | (k, v) <- KM.toList km]))
canonicalizeVal (Array arr) = Array (V.map canonicalizeVal arr)
canonicalizeVal v = v

canonicalJsonBytes :: ToJSON a => a -> ByteString
canonicalJsonBytes = BL.toStrict . encode . canonicalizeVal . toJSON

computePayloadBlake3 :: ToJSON a => a -> Text
computePayloadBlake3 = blake3Hex . canonicalJsonBytes

parseSaveTolerant :: ByteString -> Either Text (SaveEnvelope GenericSaveState)
parseSaveTolerant raw = case eitherDecodeStrict' @(SaveEnvelope GenericSaveState) raw of
  Left err -> Left (T.pack err)
  Right env -> Right env

parseOptionsTolerant :: ByteString -> Either Text UserOptionsConfig
parseOptionsTolerant raw = case eitherDecodeStrict' @UserOptionsConfig raw of
  Left err -> Left (T.pack err)
  Right opts -> Right opts

newtype PersistenceStore = PersistenceStore
  { psRootDir :: FilePath
  }
  deriving stock (Eq, Show)

newPersistenceStore :: FilePath -> PersistenceStore
newPersistenceStore = PersistenceStore

saveAtomic ::
  ToJSON a =>
  PersistenceStore ->
  FilePath ->
  Word32 ->
  Text ->
  Word64 ->
  a ->
  IO (Either Text SaveWriteReport)
saveAtomic store relName schemaVer gameId savedTick payload = do
  let checksum = computePayloadBlake3 payload
      env = SaveEnvelope schemaVer gameId savedTick checksum payload
      bytes = BL.toStrict (encode (canonicalizeVal (toJSON env)))
      target = store.psRootDir </> relName
      tmpPath = replaceExtension target "tmp"
  res <- try @SomeException $ do
    createDirectoryIfMissing True (takeDirectory target)
    BS.writeFile tmpPath bytes
    renameFile tmpPath target
  pure $ case res of
    Left ex -> Left (T.pack (show ex))
    Right () -> Right (SaveWriteReport target (BS.length bytes) checksum)

loadTolerant ::
  forall a.
  (FromJSON a, ToJSON a) =>
  PersistenceStore ->
  FilePath ->
  Bool ->
  IO (Either Text (SaveLoadResult a))
loadTolerant store relName requireValidChecksum = do
  let target = store.psRootDir </> relName
  eBytes <- try @SomeException (BS.readFile target)
  pure $ case eBytes of
    Left ex -> Left (T.pack (show ex))
    Right bytes -> case eitherDecodeStrict' @(SaveEnvelope a) bytes of
      Left err -> Left (T.pack err)
      Right env ->
        let actual = computePayloadBlake3 env.sePayload
            valid = not (T.null env.seChecksumBlake3) && env.seChecksumBlake3 == actual
         in if requireValidChecksum && not valid
              then
                Left
                  ( "save checksum mismatch: expected "
                      <> env.seChecksumBlake3
                      <> ", actual "
                      <> actual
                  )
              else Right (SaveLoadResult env valid)
