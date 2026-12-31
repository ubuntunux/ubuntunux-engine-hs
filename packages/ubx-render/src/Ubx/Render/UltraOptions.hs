-- | Pure `StoneAge Ultra` graphics option ADTs, presets, and declarative pass graph (`IO 0%`).
module Ubx.Render.UltraOptions
  ( RenderQualityPreset (..)
  , PointLightShadowMode (..)
  , OceanQualityTier (..)
  , ToneMappingMode (..)
  , StylizedPostMode (..)
  , ColorGradeLutPreset (..)
  , DebugAovTarget (..)
  , debugAovName
  , nextDebugAovTarget
  , UltraResourceId (..)
  , UltraPassId (..)
  , UltraRenderOptions (..)
  , stoneAgeUltraDefaults
  , applyUltraPreset
  , CompiledUltraGraph (..)
  , compileUltraRenderGraph
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Render.Passes.PostFx (ColorGradeLutPreset (..))

data RenderQualityPreset
  = PresetLow
  | PresetMedium
  | PresetHigh
  | PresetUltra
  | PresetCustom
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON RenderQualityPreset
instance FromJSON RenderQualityPreset

data PointLightShadowMode
  = PointShadowNone
  | PointShadowDpsm
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON PointLightShadowMode
instance FromJSON PointLightShadowMode

data OceanQualityTier
  = OceanLow
  | OceanMedium
  | OceanHigh
  | OceanUltra
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON OceanQualityTier
instance FromJSON OceanQualityTier

data ToneMappingMode
  = ToneMapAgX
  | ToneMapAces
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ToneMappingMode
instance FromJSON ToneMappingMode

data StylizedPostMode
  = PostClean3D
  | PostTokusatsuFilm
  | PostStylizedOutline
  | PostRetro16Bit
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON StylizedPostMode
instance FromJSON StylizedPostMode

data DebugAovTarget
  = AovFinal
  | AovGBufferAlbedo
  | AovGBufferMaterial
  | AovGBufferNormal
  | AovGBufferVelocity
  | AovDepth
  | AovCsmAtlas
  | AovDpsmAtlas
  | AovGtao
  | AovSsr
  | AovSsgi
  | AovFroxelSlice
  | AovOceanIfft
  | AovBloom
  | AovHdrLit
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON DebugAovTarget
instance FromJSON DebugAovTarget

debugAovName :: DebugAovTarget -> String
debugAovName AovFinal = "final"
debugAovName AovGBufferAlbedo = "gbuffer_albedo"
debugAovName AovGBufferMaterial = "gbuffer_material"
debugAovName AovGBufferNormal = "gbuffer_normal"
debugAovName AovGBufferVelocity = "gbuffer_velocity"
debugAovName AovDepth = "scene_depth"
debugAovName AovCsmAtlas = "csm_shadow_atlas"
debugAovName AovDpsmAtlas = "dpsm_shadow_atlas"
debugAovName AovGtao = "gtao_bent_normal"
debugAovName AovSsr = "ssr"
debugAovName AovSsgi = "ssgi"
debugAovName AovFroxelSlice = "froxel_fog_3d"
debugAovName AovOceanIfft = "ocean_ifft_256"
debugAovName AovBloom = "bloom_mip0"
debugAovName AovHdrLit = "hdr_deferred_lit"

nextDebugAovTarget :: DebugAovTarget -> DebugAovTarget
nextDebugAovTarget t
  | t == maxBound = minBound
  | otherwise = succ t

data UltraResourceId
  = UResCsmAtlas
  | UResDpsmAtlas
  | UResOceanIfft
  | UResLightProbeIbl
  | UResBrdfLut
  | UResAtmoLuts
  | UResGBuffer4Mrt
  | UResSceneDepth
  | UResHizPyramid
  | UResGtaoSsrSsgi
  | UResClusterLightGrid
  | UResFroxelFog3D
  | UResHdrLit
  | UResHdrComposite
  | UResHdrOpaqueCopy
  | UResSceneColorMips
  | UResTaauHistory
  | UResPostFxLdr
  | UResPresentTarget
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON UltraResourceId
instance FromJSON UltraResourceId

data UltraPassId
  = UPassBakeLuts
  | UPassHiZCull
  | UPassShadowAtlas
  | UPassOceanIfftAndParticles
  | UPassLightProbeIbl
  | UPassGBuffer4Mrt
  | UPassDecalsAndMinZ
  | UPassGiAndClusterCull
  | UPassFroxelFog
  | UPassDeferredLightingUltra
  | UPassAtmoWaterAndFx
  | UPassPostFxUltra
  | UPassOverlayAndPresent
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON UltraPassId
instance FromJSON UltraPassId

data UltraRenderOptions = UltraRenderOptions
  { uroPreset :: !RenderQualityPreset
  , uroRenderScale :: !Float
  , uroCsmCascades :: !Word32
  , uroEnablePcss :: !Bool
  , uroEnableContactShadow :: !Bool
  , uroPointShadowMode :: !PointLightShadowMode
  , uroEnableHiZCull :: !Bool
  , uroEnableGtao :: !Bool
  , uroEnableSsr :: !Bool
  , uroEnableSsgi :: !Bool
  , uroEnableHalfLambert :: !Bool
  , uroEnableShadowTint :: !Bool
  , uroEnableRimLight :: !Bool
  , uroEnableFoliageSss :: !Bool
  , uroEnableVolumetricFog :: !Bool
  , uroEnableHeightFog :: !Bool
  , uroEnableOceanIfft :: !Bool
  , uroOceanQuality :: !OceanQualityTier
  , uroEnableOceanCaustics :: !Bool
  , uroEnableClouds :: !Bool
  , uroEnableAutoExposure :: !Bool
  , uroEnableGodRays :: !Bool
  , uroEnableDepthOfField :: !Bool
  , uroEnableBloom :: !Bool
  , uroEnableMotionBlur :: !Bool
  , uroEnableTaauRcas :: !Bool
  , uroEnableGpuParticles :: !Bool
  , uroToneMapping :: !ToneMappingMode
  , uroStylizedMode :: !StylizedPostMode
  , uroDebugAov :: !DebugAovTarget
  , uroShowHud :: !Bool
  , uroShowDebugWire :: !Bool
  , uroExposure :: !Float
  , uroBloomIntensity :: !Float
  , uroGodRaysIntensity :: !Float
  , uroDofIntensity :: !Float
  , uroMotionBlurIntensity :: !Float
  , uroFogDensity :: !Float
  , uroEnableRcas :: !Bool
  , uroLutPreset :: !ColorGradeLutPreset
  , uroLutStrength :: !Float
  , uroReduceFlash :: !Bool
  , uroTimeOfDayHours :: !Float
  , uroMoonPhase :: !Float
  , uroEclipseProgress :: !Float
  , uroCloudCoverage :: !Float
  , uroRainIntensity :: !Float
  , uroWetness :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UltraRenderOptions
instance FromJSON UltraRenderOptions

-- | Default options matching `StoneAge` `RenderQualityLevel::Ultra` verbatim.
stoneAgeUltraDefaults :: UltraRenderOptions
stoneAgeUltraDefaults =
  UltraRenderOptions
    { uroPreset = PresetUltra
    , uroRenderScale = 1.0
    , uroCsmCascades = 4
    , uroEnablePcss = True
    , uroEnableContactShadow = True
    , uroPointShadowMode = PointShadowDpsm
    , uroEnableHiZCull = True
    , uroEnableGtao = True
    , uroEnableSsr = True
    , uroEnableSsgi = True
    , uroEnableHalfLambert = True
    , uroEnableShadowTint = True
    , uroEnableRimLight = True
    , uroEnableFoliageSss = True
    , uroEnableVolumetricFog = True
    , uroEnableHeightFog = True
    , uroEnableOceanIfft = True
    , uroOceanQuality = OceanUltra
    , uroEnableOceanCaustics = True
    , uroEnableClouds = True
    , uroEnableAutoExposure = True
    , uroEnableGodRays = True
    , uroEnableDepthOfField = True
    , uroEnableBloom = True
    , uroEnableMotionBlur = True
    , uroEnableTaauRcas = True
    , uroEnableGpuParticles = True
    , uroToneMapping = ToneMapAgX
    , uroStylizedMode = PostClean3D
    , uroDebugAov = AovFinal
    , uroShowHud = True
    , uroShowDebugWire = True
    , uroExposure = 0.90
    , uroBloomIntensity = 0.35
    , uroGodRaysIntensity = 0.52
    , uroDofIntensity = 0.35
    , uroMotionBlurIntensity = 1.0
    , uroFogDensity = 0.0020
    , uroEnableRcas = True
    , uroLutPreset = LutNeutral
    , uroLutStrength = 0.0
    , uroReduceFlash = False
    , uroTimeOfDayHours = 10.5
    , uroMoonPhase = 0.5
    , uroEclipseProgress = 2.0
    , uroCloudCoverage = 0.58
    , uroRainIntensity = 0.0
    , uroWetness = 0.0
    }

applyUltraPreset :: RenderQualityPreset -> UltraRenderOptions -> UltraRenderOptions
applyUltraPreset PresetCustom opts = opts {uroPreset = PresetCustom}
applyUltraPreset PresetUltra _ = stoneAgeUltraDefaults
applyUltraPreset PresetHigh opts =
  opts
    { uroPreset = PresetHigh
    , uroRenderScale = 1.0
    , uroCsmCascades = 3
    , uroEnablePcss = True
    , uroEnableContactShadow = True
    , uroPointShadowMode = PointShadowDpsm
    , uroEnableGtao = True
    , uroEnableSsr = True
    , uroEnableSsgi = False
    , uroEnableVolumetricFog = True
    , uroOceanQuality = OceanHigh
    , uroEnableOceanCaustics = True
    , uroEnableClouds = True
    , uroEnableBloom = True
    , uroEnableGodRays = True
    , uroEnableDepthOfField = True
    }
applyUltraPreset PresetMedium opts =
  opts
    { uroPreset = PresetMedium
    , uroRenderScale = 1.0
    , uroCsmCascades = 2
    , uroEnablePcss = False
    , uroEnableContactShadow = False
    , uroPointShadowMode = PointShadowDpsm
    , uroEnableGtao = False
    , uroEnableSsr = False
    , uroEnableSsgi = False
    , uroEnableVolumetricFog = False
    , uroOceanQuality = OceanMedium
    , uroEnableOceanCaustics = True
    , uroEnableClouds = True
    , uroEnableBloom = True
    , uroEnableGodRays = True
    , uroEnableDepthOfField = False
    }
applyUltraPreset PresetLow opts =
  opts
    { uroPreset = PresetLow
    , uroRenderScale = 0.67
    , uroCsmCascades = 1
    , uroEnablePcss = False
    , uroEnableContactShadow = False
    , uroPointShadowMode = PointShadowNone
    , uroEnableGtao = False
    , uroEnableSsr = False
    , uroEnableSsgi = False
    , uroEnableVolumetricFog = False
    , uroOceanQuality = OceanLow
    , uroEnableOceanCaustics = False
    , uroEnableClouds = False
    , uroEnableBloom = False
    , uroEnableGodRays = False
    , uroEnableDepthOfField = False
    }

data CompiledUltraGraph = CompiledUltraGraph
  { cugActivePasses :: ![UltraPassId]
  , cugSkippedPasses :: ![UltraPassId]
  , cugTouchedResources :: ![UltraResourceId]
  }
  deriving stock (Eq, Show, Generic)

compileUltraRenderGraph :: UltraRenderOptions -> CompiledUltraGraph
compileUltraRenderGraph opts =
  let hasShadow = opts.uroCsmCascades > 0 || opts.uroPointShadowMode == PointShadowDpsm
      hasFog = opts.uroEnableVolumetricFog && opts.uroEnableHeightFog && opts.uroFogDensity > 0.001
      keep p = case p of
        UPassShadowAtlas -> hasShadow
        UPassFroxelFog -> hasFog
        _ -> True
      allP = [minBound .. maxBound] :: [UltraPassId]
      act = filter keep allP
      skip = filter (not . keep) allP
      res =
        [UResCsmAtlas | opts.uroCsmCascades > 0]
          <> [UResDpsmAtlas | opts.uroPointShadowMode == PointShadowDpsm]
          <> [UResOceanIfft | opts.uroEnableOceanIfft]
          <> [UResLightProbeIbl, UResBrdfLut, UResAtmoLuts, UResGBuffer4Mrt, UResSceneDepth, UResHizPyramid]
          <> [UResGtaoSsrSsgi | opts.uroEnableGtao || opts.uroEnableSsr || opts.uroEnableSsgi]
          <> [UResClusterLightGrid]
          <> [UResFroxelFog3D | hasFog]
          <> [ UResHdrLit
             , UResHdrComposite
             , UResHdrOpaqueCopy
             , UResSceneColorMips
             , UResTaauHistory
             , UResPostFxLdr
             , UResPresentTarget
             ]
   in CompiledUltraGraph act skip res
