{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | GPU `Storable` layouts, mip-chain image handle, output target, and timing telemetry
-- for the unified `StoneAge Ultra` `FullGraphicsRuntime`.
module Ubx.Render.Vk.FullGfxTypes
  ( GpuImageMipChain (..)
  , CullCameraUbo (..)
  , ClusterCameraUbo (..)
  , UltraLightingUbo (..)
  , FroxelUltraUbo (..)
  , GpuParticle (..)
  , FxVertex (..)
  , DebugWireVertex (..)
  , Sprite2dVertex (..)
  , FullGfxOutput (..)
  , FullGfxPassTimings (..)
  , emptyPassTimings
  , FullGfxFrameResult (..)
  )
where

import Data.Aeson (ToJSON)
import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)
import Ubx.Core.Math (Mat4, Vec2 (..), Vec3 (..), Vec4)
import Vulkan.Core10 qualified as Vk

data GpuImageMipChain = GpuImageMipChain
  { gimcImage :: !Vk.Image
  , gimcMemory :: !Vk.DeviceMemory
  , gimcFullView :: !Vk.ImageView
  , gimcMipViews :: ![Vk.ImageView]
  , gimcFormat :: !Vk.Format
  , gimcWidth :: !Word32
  , gimcHeight :: !Word32
  , gimcMipLevels :: !Word32
  }

-- | 160-byte UBO matching `glsl/culling/hiz_cull_compact_ultra.comp`.
data CullCameraUbo = CullCameraUbo
  { ccuPrevViewProj :: !Mat4
  , ccuFrustumPlanes :: !(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
  }
  deriving stock (Eq, Show)

instance Storable CullCameraUbo where
  sizeOf _ = 160
  alignment _ = 4
  peek p = do
    vp <- peekByteOff p 0
    p0 <- peekByteOff p 64
    p1 <- peekByteOff p 80
    p2 <- peekByteOff p 96
    p3 <- peekByteOff p 112
    p4 <- peekByteOff p 128
    p5 <- peekByteOff p 144
    pure (CullCameraUbo vp (p0, p1, p2, p3, p4, p5))
  poke p u = do
    let (p0, p1, p2, p3, p4, p5) = u.ccuFrustumPlanes
    pokeByteOff p 0 u.ccuPrevViewProj
    pokeByteOff p 64 p0
    pokeByteOff p 80 p1
    pokeByteOff p 96 p2
    pokeByteOff p 112 p3
    pokeByteOff p 128 p4
    pokeByteOff p 144 p5

-- | 160-byte UBO matching `glsl/lighting/cluster_cull_lights.comp`.
data ClusterCameraUbo = ClusterCameraUbo
  { cluViewCamRel :: !Mat4
  , cluInvProj :: !Mat4
  , cluScreenNearFar :: !Vec4
  , cluDimsLights :: !(Word32, Word32, Word32, Word32)
  }
  deriving stock (Eq, Show)

instance Storable ClusterCameraUbo where
  sizeOf _ = 160
  alignment _ = 4
  peek p = do
    v <- peekByteOff p 0
    ip <- peekByteOff p 64
    snf <- peekByteOff p 128
    d0 <- peekByteOff p 144
    d1 <- peekByteOff p 148
    d2 <- peekByteOff p 152
    d3 <- peekByteOff p 156
    pure (ClusterCameraUbo v ip snf (d0, d1, d2, d3))
  poke p u = do
    let (d0, d1, d2, d3) = u.cluDimsLights
    pokeByteOff p 0 u.cluViewCamRel
    pokeByteOff p 64 u.cluInvProj
    pokeByteOff p 128 u.cluScreenNearFar
    pokeByteOff p 144 d0
    pokeByteOff p 148 d1
    pokeByteOff p 152 d2
    pokeByteOff p 156 d3

-- | 720-byte UBO matching `glsl/lighting/deferred_lighting_ultra.comp`.
data UltraLightingUbo = UltraLightingUbo
  { uluViewProj :: !Mat4
  , uluInvViewProj :: !Mat4
  , uluViewCamRel :: !Mat4
  , uluCsmVp :: !(Mat4, Mat4, Mat4, Mat4)
  , uluCsmSplitsM :: !Vec4
  , uluCsmTexelSizes :: !Vec4
  , uluDpsmPosRad :: !(Vec4, Vec4, Vec4, Vec4)
  , uluSunDirIntensity :: !Vec4
  , uluSunColorExposure :: !Vec4
  , uluMoonDirIntensity :: !Vec4
  , uluMoonColorIbl :: !Vec4
  , uluScreenSizeInv :: !Vec4
  , uluGiFlags :: !Vec4
  , uluFlags0 :: !(Word32, Word32, Word32, Word32)
  , uluFlags1 :: !(Word32, Word32, Word32, Word32)
  , uluClusterInfo :: !(Word32, Word32, Word32, Word32)
  , uluNearFarPad :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable UltraLightingUbo where
  sizeOf _ = 720
  alignment _ = 4
  peek p = do
    vp <- peekByteOff p 0
    ivp <- peekByteOff p 64
    vc <- peekByteOff p 128
    c0 <- peekByteOff p 192
    c1 <- peekByteOff p 256
    c2 <- peekByteOff p 320
    c3 <- peekByteOff p 384
    cs <- peekByteOff p 448
    ct <- peekByteOff p 464
    d0 <- peekByteOff p 480
    d1 <- peekByteOff p 496
    d2 <- peekByteOff p 512
    d3 <- peekByteOff p 528
    sd <- peekByteOff p 544
    sc <- peekByteOff p 560
    md <- peekByteOff p 576
    mc <- peekByteOff p 592
    ss <- peekByteOff p 608
    gi <- peekByteOff p 624
    f0 <- (,,,) <$> peekByteOff p 640 <*> peekByteOff p 644 <*> peekByteOff p 648 <*> peekByteOff p 652
    f1 <- (,,,) <$> peekByteOff p 656 <*> peekByteOff p 660 <*> peekByteOff p 664 <*> peekByteOff p 668
    ci <- (,,,) <$> peekByteOff p 672 <*> peekByteOff p 676 <*> peekByteOff p 680 <*> peekByteOff p 684
    nf <- peekByteOff p 688
    pure
      (UltraLightingUbo vp ivp vc (c0, c1, c2, c3) cs ct (d0, d1, d2, d3) sd sc md mc ss gi f0 f1 ci nf)
  poke p u = do
    let (c0, c1, c2, c3) = u.uluCsmVp
        (d0, d1, d2, d3) = u.uluDpsmPosRad
        (f0a, f0b, f0c, f0d) = u.uluFlags0
        (f1a, f1b, f1c, f1d) = u.uluFlags1
        (ca, cb, cc, cd) = u.uluClusterInfo
    pokeByteOff p 0 u.uluViewProj
    pokeByteOff p 64 u.uluInvViewProj
    pokeByteOff p 128 u.uluViewCamRel
    pokeByteOff p 192 c0
    pokeByteOff p 256 c1
    pokeByteOff p 320 c2
    pokeByteOff p 384 c3
    pokeByteOff p 448 u.uluCsmSplitsM
    pokeByteOff p 464 u.uluCsmTexelSizes
    pokeByteOff p 480 d0
    pokeByteOff p 496 d1
    pokeByteOff p 512 d2
    pokeByteOff p 528 d3
    pokeByteOff p 544 u.uluSunDirIntensity
    pokeByteOff p 560 u.uluSunColorExposure
    pokeByteOff p 576 u.uluMoonDirIntensity
    pokeByteOff p 592 u.uluMoonColorIbl
    pokeByteOff p 608 u.uluScreenSizeInv
    pokeByteOff p 624 u.uluGiFlags
    pokeByteOff p 640 f0a
    pokeByteOff p 644 f0b
    pokeByteOff p 648 f0c
    pokeByteOff p 652 f0d
    pokeByteOff p 656 f1a
    pokeByteOff p 660 f1b
    pokeByteOff p 664 f1c
    pokeByteOff p 668 f1d
    pokeByteOff p 672 ca
    pokeByteOff p 676 cb
    pokeByteOff p 680 cc
    pokeByteOff p 684 cd
    pokeByteOff p 688 u.uluNearFarPad

-- | 544-byte UBO matching `glsl/volumetrics/froxel_inject_atlas_ultra.comp`.
data FroxelUltraUbo = FroxelUltraUbo
  { fuuInvViewProj :: !Mat4
  , fuuPrevViewProj :: !Mat4
  , fuuCsmVp :: !(Mat4, Mat4, Mat4, Mat4)
  , fuuCsmSplitsM :: !Vec4
  , fuuDpsmPosRad :: !(Vec4, Vec4, Vec4, Vec4)
  , fuuSunDirDensity :: !Vec4
  , fuuSunColorG :: !Vec4
  , fuuMoonDirTemporal :: !Vec4
  , fuuFogParams :: !Vec4
  , fuuCounts :: !(Word32, Word32, Word32, Word32)
  }
  deriving stock (Eq, Show)

instance Storable FroxelUltraUbo where
  sizeOf _ = 544
  alignment _ = 4
  peek p = do
    ivp <- peekByteOff p 0
    pvp <- peekByteOff p 64
    c0 <- peekByteOff p 128
    c1 <- peekByteOff p 192
    c2 <- peekByteOff p 256
    c3 <- peekByteOff p 320
    cs <- peekByteOff p 384
    d0 <- peekByteOff p 400
    d1 <- peekByteOff p 416
    d2 <- peekByteOff p 432
    d3 <- peekByteOff p 448
    sd <- peekByteOff p 464
    sc <- peekByteOff p 480
    md <- peekByteOff p 496
    fp <- peekByteOff p 512
    cn <- (,,,) <$> peekByteOff p 528 <*> peekByteOff p 532 <*> peekByteOff p 536 <*> peekByteOff p 540
    pure (FroxelUltraUbo ivp pvp (c0, c1, c2, c3) cs (d0, d1, d2, d3) sd sc md fp cn)
  poke p u = do
    let (c0, c1, c2, c3) = u.fuuCsmVp
        (d0, d1, d2, d3) = u.fuuDpsmPosRad
        (a, b, c, d) = u.fuuCounts
    pokeByteOff p 0 u.fuuInvViewProj
    pokeByteOff p 64 u.fuuPrevViewProj
    pokeByteOff p 128 c0
    pokeByteOff p 192 c1
    pokeByteOff p 256 c2
    pokeByteOff p 320 c3
    pokeByteOff p 384 u.fuuCsmSplitsM
    pokeByteOff p 400 d0
    pokeByteOff p 416 d1
    pokeByteOff p 432 d2
    pokeByteOff p 448 d3
    pokeByteOff p 464 u.fuuSunDirDensity
    pokeByteOff p 480 u.fuuSunColorG
    pokeByteOff p 496 u.fuuMoonDirTemporal
    pokeByteOff p 512 u.fuuFogParams
    pokeByteOff p 528 a
    pokeByteOff p 532 b
    pokeByteOff p 536 c
    pokeByteOff p 540 d

-- | 80-byte GPU particle matching `glsl/fx/particle_sim.comp`.
data GpuParticle = GpuParticle
  { gpPosLife :: !Vec4
  , gpVelAge :: !Vec4
  , gpColorStart :: !Vec4
  , gpColorEnd :: !Vec4
  , gpSizeFlags :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable GpuParticle where
  sizeOf _ = 80
  alignment _ = 4
  peek p =
    GpuParticle
      <$> peekByteOff p 0
      <*> peekByteOff p 16
      <*> peekByteOff p 32
      <*> peekByteOff p 48
      <*> peekByteOff p 64
  poke p g = do
    pokeByteOff p 0 g.gpPosLife
    pokeByteOff p 16 g.gpVelAge
    pokeByteOff p 32 g.gpColorStart
    pokeByteOff p 48 g.gpColorEnd
    pokeByteOff p 64 g.gpSizeFlags

-- | 48-byte FX vertex matching `glsl/fx/particle_sim.comp` & `slang/passes/fx_translucent.slang`.
data FxVertex = FxVertex
  { fxvPosPad :: !Vec4
  , fxvUvMode :: !Vec4
  , fxvColor :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable FxVertex where
  sizeOf _ = 48
  alignment _ = 4
  peek p =
    FxVertex
      <$> peekByteOff p 0
      <*> peekByteOff p 16
      <*> peekByteOff p 32
  poke p v = do
    pokeByteOff p 0 v.fxvPosPad
    pokeByteOff p 16 v.fxvUvMode
    pokeByteOff p 32 v.fxvColor

-- | 28-byte vertex matching `slang/passes/debug_wire.slang`.
data DebugWireVertex = DebugWireVertex
  { dwvPos :: !Vec3
  , dwvColor :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable DebugWireVertex where
  sizeOf _ = 28
  alignment _ = 4
  peek p = do
    x <- peekByteOff p 0
    y <- peekByteOff p 4
    z <- peekByteOff p 8
    c <- peekByteOff p 12
    pure (DebugWireVertex (Vec3 x y z) c)
  poke p v = do
    pokeByteOff p 0 v.dwvPos.v3x
    pokeByteOff p 4 v.dwvPos.v3y
    pokeByteOff p 8 v.dwvPos.v3z
    pokeByteOff p 12 v.dwvColor

-- | 36-byte vertex matching `slang/passes/sprite_2d.slang`.
data Sprite2dVertex = Sprite2dVertex
  { s2vPos :: !Vec3
  , s2vUv :: !Vec2
  , s2vColor :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable Sprite2dVertex where
  sizeOf _ = 36
  alignment _ = 4
  peek p = do
    x <- peekByteOff p 0
    y <- peekByteOff p 4
    z <- peekByteOff p 8
    u <- peekByteOff p 12
    v <- peekByteOff p 16
    c <- peekByteOff p 20
    pure (Sprite2dVertex (Vec3 x y z) (Vec2 u v) c)
  poke p sv = do
    pokeByteOff p 0 sv.s2vPos.v3x
    pokeByteOff p 4 sv.s2vPos.v3y
    pokeByteOff p 8 sv.s2vPos.v3z
    pokeByteOff p 12 sv.s2vUv.v2x
    pokeByteOff p 16 sv.s2vUv.v2y
    pokeByteOff p 20 sv.s2vColor

data FullGfxOutput
  = FullGfxHeadless
  | FullGfxSwapchain !Vk.Image !Vk.ImageView !Bool

data FullGfxPassTimings = FullGfxPassTimings
  { fgptTotalMs :: !Double
  , fgptCullShadowMs :: !Double
  , fgptOceanIblMs :: !Double
  , fgptGBufferMs :: !Double
  , fgptGiLightingMs :: !Double
  , fgptAtmoWaterFxMs :: !Double
  , fgptPostFxMs :: !Double
  , fgptOverlayMs :: !Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FullGfxPassTimings

emptyPassTimings :: FullGfxPassTimings
emptyPassTimings = FullGfxPassTimings 0 0 0 0 0 0 0 0

data FullGfxFrameResult = FullGfxFrameResult
  { fgfrTimings :: !FullGfxPassTimings
  , fgfrVisibleInstances :: !Word32
  , fgfrTotalInstances :: !Word32
  , fgfrCulledInstances :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FullGfxFrameResult
