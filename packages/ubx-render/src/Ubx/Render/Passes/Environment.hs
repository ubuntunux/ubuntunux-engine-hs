-- | Pure configuration types and presets for Phase 7-D environment & translucent passes:
-- Bruneton Precomputed Atmosphere, 3D Froxel Volumetric Fog, FFT Ocean & unified water,
-- and procedural stylized FX. (`IO` 0%).
module Ubx.Render.Passes.Environment
  ( AtmosphereParams (..)
  , atmosphereDay
  , atmosphereTwilight
  , atmosphereNight
  , FroxelFogConfig (..)
  , defaultFroxelFog
  , WaterSurfaceKind (..)
  , waterSurfaceParams
  , OceanWaterConfig (..)
  , defaultOceanWater
  , StylizedFxConfig (..)
  , defaultStylizedFx
  , stylizedFxParams
  , phase7dRenderGraphPasses
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..), Vec3 (..), Vec4 (..))

-- | Real-time Bruneton atmosphere parameters shared with tuning tools.
data AtmosphereParams = AtmosphereParams
  { apRayleighScale :: !Vec3
  , apRayleighHeightKm :: !Float
  , apMieScale :: !Vec3
  , apMieHeightKm :: !Float
  , apMieG :: !Float
  , apOzoneScale :: !Float
  , apPlanetRadiusKm :: !Float
  , apAtmosphereRadiusKm :: !Float
  , apGroundAlbedo :: !Float
  , apSunDir :: !Vec3
  , apSunIntensity :: !Float
  , apMoonDir :: !Vec3
  , apMoonIntensity :: !Float
  , apCloudCoverage :: !Float
  , apAerialPerspectiveScale :: !Float
  , apExposure :: !Float
  }
  deriving stock (Eq, Show, Generic)

atmosphereDay :: AtmosphereParams
atmosphereDay =
  AtmosphereParams
    { apRayleighScale = Vec3 0.0058 0.0135 0.0331
    , apRayleighHeightKm = 8.0
    , apMieScale = Vec3 0.0040 0.0040 0.0040
    , apMieHeightKm = 1.2
    , apMieG = 0.76
    , apOzoneScale = 1.0
    , apPlanetRadiusKm = 6360.0
    , apAtmosphereRadiusKm = 6420.0
    , apGroundAlbedo = 0.25
    , apSunDir = Vec3 0.35 0.56 0.75
    , apSunIntensity = 1.25
    , apMoonDir = Vec3 (-0.45) (-0.35) (-0.82)
    , apMoonIntensity = 0.10
    , apCloudCoverage = 0.45
    , apAerialPerspectiveScale = 0.005
    , apExposure = 1.05
    }

atmosphereTwilight :: AtmosphereParams
atmosphereTwilight =
  atmosphereDay
    { apSunDir = Vec3 0.58 0.04 0.81
    , apSunIntensity = 0.85
    , apMoonDir = Vec3 (-0.52) 0.44 0.73
    , apMoonIntensity = 0.50
    , apCloudCoverage = 0.60
    , apAerialPerspectiveScale = 0.009
    , apExposure = 0.62
    }

atmosphereNight :: AtmosphereParams
atmosphereNight =
  atmosphereDay
    { apSunDir = Vec3 0.35 (-0.42) 0.84
    , apSunIntensity = 0.04
    , apMoonDir = Vec3 (-0.28) 0.36 0.89
    , apMoonIntensity = 1.35
    , apCloudCoverage = 0.25
    , apAerialPerspectiveScale = 0.007
    , apExposure = 1.25
    }

-- | 3D Froxel Volumetric Fog (`inject` + Beer-Lambert `integrate`) configuration.
data FroxelFogConfig = FroxelFogConfig
  { ffcGridDims :: !(Word32, Word32, Word32)
  , ffcDensity :: !Float
  , ffcAnisotropyG :: !Float
  , ffcHeightFalloff :: !Float
  , ffcFarM :: !Float
  , ffcExtinctionScale :: !Float
  , ffcSunColor :: !Vec3
  , ffcEnabled :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultFroxelFog :: FroxelFogConfig
defaultFroxelFog =
  FroxelFogConfig
    { ffcGridDims = (80, 45, 32)
    , ffcDensity = 0.014
    , ffcAnisotropyG = 0.62
    , ffcHeightFalloff = 2.0
    , ffcFarM = 105.0
    , ffcExtinctionScale = 1.0
    , ffcSunColor = Vec3 1.0 0.90 0.74
    , ffcEnabled = True
    }

-- | Water surface archetype routed through unified `water_surface.slang`.
data WaterSurfaceKind
  = WaterInfiniteOcean
  | WaterLake
  | WaterRiver
  | WaterWaterfall
  | WaterCavePool
  deriving stock (Eq, Show, Generic)

-- | Packs `(flow_speed, waterfall_flag, absorption, foam_boost)` into `MaterialDataGpu.surface_params_0`.
waterSurfaceParams :: WaterSurfaceKind -> Vec4
waterSurfaceParams WaterInfiniteOcean = Vec4 0.55 0.0 0.85 1.35
waterSurfaceParams WaterLake = Vec4 0.35 0.0 0.65 1.2
waterSurfaceParams WaterRiver = Vec4 0.90 0.0 0.55 1.4
waterSurfaceParams WaterWaterfall = Vec4 1.1 1.0 0.35 1.5
waterSurfaceParams WaterCavePool = Vec4 0.15 0.0 0.75 0.8

-- | Shared-memory Compute FFT Ocean spectrum parameters.
data OceanWaterConfig = OceanWaterConfig
  { owcGridSize :: !Word32
  , owcWindSpeed :: !Float
  , owcRainIntensity :: !Float
  , owcWindDir :: !Vec2
  , owcPatchSizeM :: !Float
  , owcChoppiness :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultOceanWater :: OceanWaterConfig
defaultOceanWater =
  OceanWaterConfig
    { owcGridSize = 128
    , owcWindSpeed = 6.5
    , owcRainIntensity = 0.35
    , owcWindDir = Vec2 0.8 0.6
    , owcPatchSizeM = 32.0
    , owcChoppiness = 1.1
    }

-- | Procedural stylized flame / aura / energy-shield forward FX config.
data StylizedFxConfig = StylizedFxConfig
  { sfcWaveAmplitude :: !Float
  , sfcWaveFrequency :: !Float
  , sfcRimIntensity :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultStylizedFx :: StylizedFxConfig
defaultStylizedFx =
  StylizedFxConfig
    { sfcWaveAmplitude = 0.08
    , sfcWaveFrequency = 6.5
    , sfcRimIntensity = 1.4
    }

stylizedFxParams :: StylizedFxConfig -> Vec4
stylizedFxParams c = Vec4 c.sfcWaveAmplitude c.sfcWaveFrequency c.sfcRimIntensity 0.0

-- | Logical Phase 7-D RenderGraph feature identifiers in execution order.
phase7dRenderGraphPasses :: [Text]
phase7dRenderGraphPasses =
  [ "bruneton_atmosphere_sky"
  , "froxel_volumetric_fog_3d"
  , "fft_ocean_unified_water"
  , "forward_stylized_fx"
  ]

instance ToJSON AtmosphereParams where
  toJSON p =
    object
      [ "sun_intensity" .= p.apSunIntensity
      , "moon_intensity" .= p.apMoonIntensity
      , "cloud_coverage" .= p.apCloudCoverage
      , "exposure" .= p.apExposure
      ]
