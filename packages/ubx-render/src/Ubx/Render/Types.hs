module Ubx.Render.Types
  ( RendererConfig (..)
  , defaultRendererConfig
  , StaticVertex (..)
  , CameraUniformData (..)
  , DrawPushConstants (..)
  , ShaderBinaryPair (..)
  , OffscreenFrameResult (..)
  , ValidationCounters (..)
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word32)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4, Vec2 (..), Vec3 (..), Vec4 (..))
import Ubx.Core.Schema (OffscreenRenderTelemetry)

data RendererConfig = RendererConfig
  { rcAppName :: !Text
  , rcWidth :: !Word32
  , rcHeight :: !Word32
  , rcEnableValidation :: !Bool
  , rcPreferDiscreteGpu :: !Bool
  }
  deriving stock (Eq, Show)

defaultRendererConfig :: RendererConfig
defaultRendererConfig =
  RendererConfig
    { rcAppName = "ubuntunux-engine-hs"
    , rcWidth = 1280
    , rcHeight = 720
    , rcEnableValidation = True
    , rcPreferDiscreteGpu = True
    }

data StaticVertex = StaticVertex
  { svPos :: !Vec3
  , svNorm :: !Vec3
  , svUv :: !Vec2
  }
  deriving stock (Eq, Show)

instance Storable StaticVertex where
  sizeOf _ = 32
  alignment _ = 4
  peek ptr = do
    let p = castPtr ptr
    px <- peekElemOff p 0
    py <- peekElemOff p 1
    pz <- peekElemOff p 2
    nx <- peekElemOff p 3
    ny <- peekElemOff p 4
    nz <- peekElemOff p 5
    u <- peekElemOff p 6
    v <- peekElemOff p 7
    pure (StaticVertex (Vec3 px py pz) (Vec3 nx ny nz) (Vec2 u v))
  poke ptr (StaticVertex (Vec3 px py pz) (Vec3 nx ny nz) (Vec2 u v)) = do
    let p = castPtr ptr
    pokeElemOff p 0 px
    pokeElemOff p 1 py
    pokeElemOff p 2 pz
    pokeElemOff p 3 nx
    pokeElemOff p 4 ny
    pokeElemOff p 5 nz
    pokeElemOff p 6 u
    pokeElemOff p 7 v

-- | Matches `CameraUniform` in `shaders/slang/common/camera.slang` (160 bytes).
data CameraUniformData = CameraUniformData
  { cudViewProjCamRel :: !Mat4
  , cudViewCamRel :: !Mat4
  , cudSunDirIntensity :: !Vec4
  , cudCameraWorldPosPad :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable CameraUniformData where
  sizeOf _ = 160
  alignment _ = 4
  peek ptr = do
    let p = castPtr ptr
    vp <- peekByteOff p 0
    v <- peekByteOff p 64
    sun <- peekByteOff p 128
    cam <- peekByteOff p 144
    pure (CameraUniformData vp v sun cam)
  poke ptr (CameraUniformData vp v sun cam) = do
    let p = castPtr ptr
    pokeByteOff p 0 vp
    pokeByteOff p 64 v
    pokeByteOff p 128 sun
    pokeByteOff p 144 cam

-- | Matches `DrawPushConstants` in `shaders/slang/passes/static_pbr.slang` (96 bytes).
data DrawPushConstants = DrawPushConstants
  { dpcCameraRelModel :: !Mat4
  , dpcBaseColorFactor :: !Vec4
  , dpcPbrParams :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable DrawPushConstants where
  sizeOf _ = 96
  alignment _ = 4
  peek ptr = do
    let p = castPtr ptr
    m <- peekByteOff p 0
    c <- peekByteOff p 64
    r <- peekByteOff p 80
    pure (DrawPushConstants m c r)
  poke ptr (DrawPushConstants m c r) = do
    let p = castPtr ptr
    pokeByteOff p 0 m
    pokeByteOff p 64 c
    pokeByteOff p 80 r

data ShaderBinaryPair = ShaderBinaryPair
  { sbpSourceLabel :: !Text
  , sbpVertexSpirv :: !ByteString
  , sbpFragmentSpirv :: !ByteString
  , sbpVertexEntry :: !Text
  , sbpFragmentEntry :: !Text
  }
  deriving stock (Eq, Show)

data OffscreenFrameResult = OffscreenFrameResult
  { ofrPngBytes :: !ByteString
  , ofrTelemetry :: !OffscreenRenderTelemetry
  }
  deriving stock (Eq, Show)

data ValidationCounters = ValidationCounters
  { vcErrors :: !Word32
  , vcWarnings :: !Word32
  }
  deriving stock (Eq, Show)
