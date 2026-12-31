module Ubx.Core.Schema.FramePacket
  ( CameraState (..)
  , DrawItem (..)
  , RenderFramePacket (..)
  , ScreenSpaceEntityBbox (..)
  , OffscreenRenderTelemetry (..)
  , UiDrawCmd (..)
  , Sprite2dDrawCmd (..)
  , DebugPrimitive (..)
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Text (Text)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math (Aabb, Mat4, Vec3, Vec4)
import Ubx.Core.Schema.JsonSchema (HasJsonSchema (..))

data CameraState = CameraState
  { camPosition :: !Vec3
  , camTarget :: !Vec3
  , camUp :: !Vec3
  , camFovDeg :: !Float
  , camNear :: !Float
  , camFar :: !Float
  , camSunDir :: !Vec3
  , camSunIntensity :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData CameraState
instance ToJSON CameraState
instance FromJSON CameraState
instance HasJsonSchema CameraState

data DrawItem = DrawItem
  { diEntityId :: !EntityId
  , diLabel :: !Text
  , diMeshPath :: !Text
  , diMaterialPath :: !Text
  , diTexturePath :: !(Maybe Text)
  , diWorldMatrix :: !Mat4
  , diPrevWorldMatrix :: !Mat4
  , diCameraRelativeMatrix :: !Mat4
  , diPrevCameraRelativeMatrix :: !Mat4
  , diBaseColorFactor :: !Vec4
  , diPbrParams :: !Vec4
  , diLocalAabb :: !Aabb
  }
  deriving stock (Eq, Show, Generic)

instance NFData DrawItem
instance ToJSON DrawItem
instance FromJSON DrawItem
instance HasJsonSchema DrawItem

data RenderFramePacket = RenderFramePacket
  { rfpTick :: !Word64
  , rfpStateHash :: !Text
  , rfpCamera :: !CameraState
  , rfpClearColor :: !Vec4
  , rfpDraws :: ![DrawItem]
  }
  deriving stock (Eq, Show, Generic)

instance NFData RenderFramePacket
instance ToJSON RenderFramePacket
instance FromJSON RenderFramePacket
instance HasJsonSchema RenderFramePacket

data ScreenSpaceEntityBbox = ScreenSpaceEntityBbox
  { ssbEntityId :: !EntityId
  , ssbLabel :: !Text
  , ssbMinPx :: ![Float]
  , ssbMaxPx :: ![Float]
  , ssbVisible :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance NFData ScreenSpaceEntityBbox
instance ToJSON ScreenSpaceEntityBbox
instance FromJSON ScreenSpaceEntityBbox
instance HasJsonSchema ScreenSpaceEntityBbox

data OffscreenRenderTelemetry = OffscreenRenderTelemetry
  { ortDeviceName :: !Text
  , ortWidth :: !Word32
  , ortHeight :: !Word32
  , ortDrawCount :: !Word32
  , ortTriangleCount :: !Word32
  , ortGpuFrameMs :: !Double
  , ortValidationErrors :: !Word32
  , ortValidationWarnings :: !Word32
  , ortShaderSource :: !Text
  , ortBboxes :: ![ScreenSpaceEntityBbox]
  }
  deriving stock (Eq, Show, Generic)

instance NFData OffscreenRenderTelemetry
instance ToJSON OffscreenRenderTelemetry
instance FromJSON OffscreenRenderTelemetry
instance HasJsonSchema OffscreenRenderTelemetry

data UiDrawCmd = UiDrawCmd
  { udcRectXywh :: !(Float, Float, Float, Float)
  , udcUvRect :: !(Float, Float, Float, Float)
  , udcColorRgba :: !Vec4
  , udcTexture :: !(Maybe Text)
  , udcLayer :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance NFData UiDrawCmd
instance ToJSON UiDrawCmd
instance FromJSON UiDrawCmd
instance HasJsonSchema UiDrawCmd where
  jsonSchema = jsonSchema @Value

data Sprite2dDrawCmd = Sprite2dDrawCmd
  { sdcPosXy :: !(Float, Float)
  , sdcSizeXy :: !(Float, Float)
  , sdcUvRect :: !(Float, Float, Float, Float)
  , sdcColorRgba :: !Vec4
  , sdcTexture :: !Text
  , sdcZLayer :: !Int
  , sdcPixelSnap :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance NFData Sprite2dDrawCmd
instance ToJSON Sprite2dDrawCmd
instance FromJSON Sprite2dDrawCmd
instance HasJsonSchema Sprite2dDrawCmd where
  jsonSchema = jsonSchema @Value

data DebugPrimitive
  = DebugLine !Vec3 !Vec3 !Vec4
  | DebugAabb !Aabb !Vec4
  | DebugSphere !Vec3 !Float !Vec4
  deriving stock (Eq, Show, Generic)

instance NFData DebugPrimitive
instance ToJSON DebugPrimitive
instance FromJSON DebugPrimitive
instance HasJsonSchema DebugPrimitive
