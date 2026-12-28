-- | Live `RenderGraph` AOV Inspector types and 48-byte push constants (`Phase 7-A`).
-- Matches `shaders/glsl/postfx/aov_inspector.comp`.
module Ubx.Render.Passes.AovInspector
  ( AovViewType (..)
  , aovViewTypeTag
  , AovChannelMode (..)
  , aovChannelModeTag
  , AovInspectConfig (..)
  , defaultAovInspectConfig
  , AovTargetInfo (..)
  , AovPushConstants (..)
  , mkAovPushConstants
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Int (Int32)
import Data.Text (Text)
import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)

data AovViewType
  = AovTexture2D
  | AovTexture3D
  | AovTextureCube
  | AovTexture2DArray
  deriving stock (Eq, Show, Enum, Bounded, Generic)

aovViewTypeTag :: AovViewType -> Word32
aovViewTypeTag AovTexture2D = 1
aovViewTypeTag AovTexture3D = 2
aovViewTypeTag AovTextureCube = 3
aovViewTypeTag AovTexture2DArray = 5

instance ToJSON AovViewType where
  toJSON AovTexture2D = toJSON ("texture_2d" :: Text)
  toJSON AovTexture3D = toJSON ("texture_3d" :: Text)
  toJSON AovTextureCube = toJSON ("texture_cube" :: Text)
  toJSON AovTexture2DArray = toJSON ("texture_2d_array" :: Text)

data AovChannelMode
  = AovRgba
  | AovAlpha
  | AovRed
  | AovGreen
  | AovBlue
  | AovDepthLinear
  | AovAbsRgb
  deriving stock (Eq, Show, Enum, Bounded, Generic)

aovChannelModeTag :: AovChannelMode -> Word32
aovChannelModeTag AovRgba = 0
aovChannelModeTag AovAlpha = 1
aovChannelModeTag AovRed = 2
aovChannelModeTag AovGreen = 3
aovChannelModeTag AovBlue = 4
aovChannelModeTag AovDepthLinear = 5
aovChannelModeTag AovAbsRgb = 6

data AovInspectConfig = AovInspectConfig
  { aicEnabled :: !Bool
  , aicTargetName :: !Text
  , aicMipLevel :: !Word32
  , aicSliceOrLayer :: !(Maybe Word32)
  , aicChannelMode :: !AovChannelMode
  , aicRangeMin :: !Float
  , aicRangeMax :: !Float
  , aicPipRect :: !(Maybe (Float, Float, Float, Float))
  }
  deriving stock (Eq, Show, Generic)

defaultAovInspectConfig :: AovInspectConfig
defaultAovInspectConfig =
  AovInspectConfig
    { aicEnabled = False
    , aicTargetName = "internal_color"
    , aicMipLevel = 0
    , aicSliceOrLayer = Nothing
    , aicChannelMode = AovRgba
    , aicRangeMin = 0.0
    , aicRangeMax = 1.0
    , aicPipRect = Nothing
    }

data AovTargetInfo = AovTargetInfo
  { atiName :: !Text
  , atiViewType :: !AovViewType
  , atiWidth :: !Word32
  , atiHeight :: !Word32
  , atiDepthOrLayers :: !Word32
  , atiMipLevels :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AovTargetInfo where
  toJSON i =
    object
      [ "name" .= i.atiName
      , "view_type" .= i.atiViewType
      , "width" .= i.atiWidth
      , "height" .= i.atiHeight
      , "depth_or_layers" .= i.atiDepthOrLayers
      , "mip_levels" .= i.atiMipLevels
      ]

-- | 48-byte push constant block matching `shaders/glsl/postfx/aov_inspector.comp`.
data AovPushConstants = AovPushConstants
  { apcDstWidth :: !Word32
  , apcDstHeight :: !Word32
  , apcViewType :: !Word32
  , apcMipLevel :: !Word32
  , apcSliceOrLayer :: !Int32
  , apcChannelMode :: !Word32
  , apcRangeMin :: !Float
  , apcRangeMax :: !Float
  , apcRectX :: !Word32
  , apcRectY :: !Word32
  , apcRectW :: !Word32
  , apcRectH :: !Word32
  }
  deriving stock (Eq, Show)

instance Storable AovPushConstants where
  sizeOf _ = 48
  alignment _ = 4
  peek p =
    AovPushConstants
      <$> peekByteOff p 0
      <*> peekByteOff p 4
      <*> peekByteOff p 8
      <*> peekByteOff p 12
      <*> peekByteOff p 16
      <*> peekByteOff p 20
      <*> peekByteOff p 24
      <*> peekByteOff p 28
      <*> peekByteOff p 32
      <*> peekByteOff p 36
      <*> peekByteOff p 40
      <*> peekByteOff p 44
  poke p pc = do
    pokeByteOff p 0 pc.apcDstWidth
    pokeByteOff p 4 pc.apcDstHeight
    pokeByteOff p 8 pc.apcViewType
    pokeByteOff p 12 pc.apcMipLevel
    pokeByteOff p 16 pc.apcSliceOrLayer
    pokeByteOff p 20 pc.apcChannelMode
    pokeByteOff p 24 pc.apcRangeMin
    pokeByteOff p 28 pc.apcRangeMax
    pokeByteOff p 32 pc.apcRectX
    pokeByteOff p 36 pc.apcRectY
    pokeByteOff p 40 pc.apcRectW
    pokeByteOff p 44 pc.apcRectH

clampF :: Float -> Float -> Float -> Float
clampF lo hi x = max lo (min hi x)

mkAovPushConstants :: AovInspectConfig -> AovViewType -> Word32 -> Word32 -> AovPushConstants
mkAovPushConstants cfg viewType dstW dstH =
  let dw = max 1 dstW
      dh = max 1 dstH
      (rx, ry, rw, rh) = case cfg.aicPipRect of
        Nothing -> (0, 0, dw, dh)
        Just (nx, ny, nw, nh) ->
          let x0 = round (clampF 0.0 1.0 nx * fromIntegral dw) :: Word32
              y0 = round (clampF 0.0 1.0 ny * fromIntegral dh) :: Word32
              x = min x0 (dw - 1)
              y = min y0 (dh - 1)
              w0 = max 1 (round (clampF 0.01 1.0 nw * fromIntegral dw) :: Word32)
              h0 = max 1 (round (clampF 0.01 1.0 nh * fromIntegral dh) :: Word32)
              w = max 1 (min w0 (dw - x))
              h = max 1 (min h0 (dh - y))
           in (x, y, w, h)
      sliceVal = maybe (-1) fromIntegral cfg.aicSliceOrLayer
      rmax = max (cfg.aicRangeMin + 1.0e-4) cfg.aicRangeMax
   in AovPushConstants
        { apcDstWidth = dw
        , apcDstHeight = dh
        , apcViewType = aovViewTypeTag viewType
        , apcMipLevel = cfg.aicMipLevel
        , apcSliceOrLayer = sliceVal
        , apcChannelMode = aovChannelModeTag cfg.aicChannelMode
        , apcRangeMin = cfg.aicRangeMin
        , apcRangeMax = rmax
        , apcRectX = rx
        , apcRectY = ry
        , apcRectW = rw
        , apcRectH = rh
        }
