-- | Deferred decals, dynamic lights, GI/SSR config, and IBL probe scheduler (`Phase 7-C`).
module Ubx.Render.Passes.DeferredLight
  ( DeferredDecalGpu (..)
  , axisAlignedDecal
  , LightDataGpu (..)
  , DeferredLightingUniform (..)
  , ScreenSpaceGiConfig (..)
  , defaultScreenSpaceGiConfig
  , LightProbeScheduler (..)
  , defaultLightProbeScheduler
  , probeShouldRebuild
  , probeMarkRebuilt
  , probeTickSkipped
  )
where

import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)
import Ubx.Core.Math (Mat4 (..), Vec4 (..))

-- | 96-byte GPU-packed projected OBB decal matching `deferred_decal.comp`.
data DeferredDecalGpu = DeferredDecalGpu
  { ddgInvWorldCamRel :: !Mat4
  , ddgColorOpacity :: !Vec4
  , ddgPbrBlend :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

instance Storable DeferredDecalGpu where
  sizeOf _ = 96
  alignment _ = 4
  peek p =
    DeferredDecalGpu
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 80
  poke p d = do
    pokeByteOff p 0 d.ddgInvWorldCamRel
    pokeByteOff p 64 d.ddgColorOpacity
    pokeByteOff p 80 d.ddgPbrBlend

axisAlignedDecal ::
  (Float, Float, Float) ->
  (Float, Float, Float) ->
  (Float, Float, Float) ->
  Float ->
  Float ->
  Float ->
  Word32 ->
  Float ->
  DeferredDecalGpu
axisAlignedDecal (cx, cy, cz) (hx, hy, hz) (cr, cg, cb) opacity roughness metallic blendMode normalFade =
  let sx = 0.5 / max 0.05 hx
      sy = 0.5 / max 0.05 hy
      sz = 0.5 / max 0.05 hz
      tx = -(cx * sx)
      ty = -(cy * sy)
      tz = -(cz * sz)
      invMat =
        Mat4
          (Vec4 sx 0.0 0.0 0.0)
          (Vec4 0.0 sy 0.0 0.0)
          (Vec4 0.0 0.0 sz 0.0)
          (Vec4 tx ty tz 1.0)
   in DeferredDecalGpu
        invMat
        (Vec4 cr cg cb opacity)
        (Vec4 roughness metallic (fromIntegral blendMode) normalFade)

-- | 48-byte dynamic point/spot light matching `deferred_lighting.comp`.
data LightDataGpu = LightDataGpu
  { ldgPositionRadius :: !Vec4
  , ldgColorIntensity :: !Vec4
  , ldgDirType :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

instance Storable LightDataGpu where
  sizeOf _ = 48
  alignment _ = 4
  peek p = LightDataGpu <$> peekByteOff p 0 <*> peekByteOff p 16 <*> peekByteOff p 32
  poke p l = do
    pokeByteOff p 0 l.ldgPositionRadius
    pokeByteOff p 16 l.ldgColorIntensity
    pokeByteOff p 32 l.ldgDirType

-- | 240-byte uniform block consumed by `deferred_lighting.comp`.
data DeferredLightingUniform = DeferredLightingUniform
  { dluViewProjCamRel :: !Mat4
  , dluInvViewProjCamRel :: !Mat4
  , dluSunDirIntensity :: !Vec4
  , dluSunColorExposure :: !Vec4
  , dluMoonDirIntensity :: !Vec4
  , dluMoonColorIbl :: !Vec4
  , dluScreenSizeInv :: !Vec4
  , dluGiFlags :: !Vec4
  , dluLightCount :: !Word32
  , dluEnableContactShadow :: !Word32
  , dluDebugView :: !Word32
  , dluPad :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance Storable DeferredLightingUniform where
  sizeOf _ = 240
  alignment _ = 4
  peek p =
    DeferredLightingUniform
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 128
      <*> peekByteOff p 144
      <*> peekByteOff p 160
      <*> peekByteOff p 176
      <*> peekByteOff p 192
      <*> peekByteOff p 208
      <*> peekByteOff p 224
      <*> peekByteOff p 228
      <*> peekByteOff p 232
      <*> peekByteOff p 236
  poke p u = do
    pokeByteOff p 0 u.dluViewProjCamRel
    pokeByteOff p 64 u.dluInvViewProjCamRel
    pokeByteOff p 128 u.dluSunDirIntensity
    pokeByteOff p 144 u.dluSunColorExposure
    pokeByteOff p 160 u.dluMoonDirIntensity
    pokeByteOff p 176 u.dluMoonColorIbl
    pokeByteOff p 192 u.dluScreenSizeInv
    pokeByteOff p 208 u.dluGiFlags
    pokeByteOff p 224 u.dluLightCount
    pokeByteOff p 228 u.dluEnableContactShadow
    pokeByteOff p 232 u.dluDebugView
    pokeByteOff p 236 u.dluPad

data ScreenSpaceGiConfig = ScreenSpaceGiConfig
  { ssgiGtaoRadiusM :: !Float
  , ssgiGtaoPower :: !Float
  , ssgiGtaoBias :: !Float
  , ssgiSsrMaxDistanceM :: !Float
  , ssgiSsrThicknessM :: !Float
  , ssgiSsrRoughnessCutoff :: !Float
  , ssgiSsrIntensity :: !Float
  , ssgiRadiusM :: !Float
  , ssgiIntensity :: !Float
  , ssgiThicknessM :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultScreenSpaceGiConfig :: ScreenSpaceGiConfig
defaultScreenSpaceGiConfig =
  ScreenSpaceGiConfig
    { ssgiGtaoRadiusM = 1.8
    , ssgiGtaoPower = 1.5
    , ssgiGtaoBias = 0.08
    , ssgiSsrMaxDistanceM = 24.0
    , ssgiSsrThicknessM = 0.65
    , ssgiSsrRoughnessCutoff = 0.68
    , ssgiSsrIntensity = 0.85
    , ssgiRadiusM = 3.6
    , ssgiIntensity = 1.15
    , ssgiThicknessM = 0.8
    }

data LightProbeScheduler = LightProbeScheduler
  { lpsBlendRatio :: !Float
  , lpsLastConvolvedRatio :: !Float
  , lpsUpdateThreshold :: !Float
  , lpsFramesSinceUpdate :: !Word32
  , lpsForceUpdate :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultLightProbeScheduler :: LightProbeScheduler
defaultLightProbeScheduler = LightProbeScheduler 0.0 (-1.0) 0.02 0 True

probeShouldRebuild :: LightProbeScheduler -> Float -> Bool
probeShouldRebuild s nextRatio =
  s.lpsForceUpdate
    || abs (max 0.0 (min 1.0 nextRatio) - s.lpsLastConvolvedRatio) >= s.lpsUpdateThreshold

probeMarkRebuilt :: Float -> LightProbeScheduler -> LightProbeScheduler
probeMarkRebuilt ratio s =
  let r = max 0.0 (min 1.0 ratio)
   in s {lpsBlendRatio = r, lpsLastConvolvedRatio = r, lpsFramesSinceUpdate = 0, lpsForceUpdate = False}

probeTickSkipped :: LightProbeScheduler -> LightProbeScheduler
probeTickSkipped s = s {lpsFramesSinceUpdate = s.lpsFramesSinceUpdate + 1}
