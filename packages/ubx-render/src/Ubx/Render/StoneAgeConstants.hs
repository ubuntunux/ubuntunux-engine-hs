-- | Exact `StoneAge Ultra` & Forest clear daytime parity constants (`IO 0%`).
module Ubx.Render.StoneAgeConstants
  ( forestTimeOfDayHours
  , forestSunLightColor
  , forestSunLightIntensity
  , forestCloudCoverage
  , forestFogDensity
  , forestFogTint
  , forestFogStartDist
  , forestGroundBounceAlbedo
  , csmSplitDepths
  , csmShadowFarM
  , csmDepthSlopeBias
  , dpsmAtlasTiles
  , dpsmTilePx
  , defaultExposure
  , defaultAutoExposureMin
  , defaultAutoExposureMax
  , defaultBokehCocScale
  , defaultBokehMaxRadiusPx
  , froxelNearM
  , froxelFarM
  , cameraFarM
  , perceptualFontGamma
  , perceptualFontContrast
  , oceanWindBase
  )
where

import Ubx.Core.Math (Vec3 (..))

forestTimeOfDayHours :: Float
forestTimeOfDayHours = 10.5

forestSunLightColor :: Vec3
forestSunLightColor = Vec3 1.25 1.18 1.06

forestSunLightIntensity :: Float
forestSunLightIntensity = 2.65

forestCloudCoverage :: Float
forestCloudCoverage = 0.58

forestFogDensity :: Float
forestFogDensity = 0.0020

forestFogTint :: Vec3
forestFogTint = Vec3 0.42 0.62 0.88

forestFogStartDist :: Float
forestFogStartDist = 35.0

forestGroundBounceAlbedo :: Vec3
forestGroundBounceAlbedo = Vec3 0.46 0.42 0.28

csmSplitDepths :: [Float]
csmSplitDepths = [18.0, 52.0, 140.0, 340.0]

csmShadowFarM :: Float
csmShadowFarM = 1000.0

csmDepthSlopeBias :: Float
csmDepthSlopeBias = -2.5

dpsmAtlasTiles :: Int
dpsmAtlasTiles = 4

dpsmTilePx :: Int
dpsmTilePx = 512

defaultExposure :: Float
defaultExposure = 0.90

defaultAutoExposureMin :: Float
defaultAutoExposureMin = 0.55

defaultAutoExposureMax :: Float
defaultAutoExposureMax = 1.45

defaultBokehCocScale :: Float
defaultBokehCocScale = 1.2

defaultBokehMaxRadiusPx :: Float
defaultBokehMaxRadiusPx = 2.5

froxelNearM :: Float
froxelNearM = 0.5

froxelFarM :: Float
froxelFarM = 160.0

cameraFarM :: Float
cameraFarM = 200000.0

perceptualFontGamma :: Float
perceptualFontGamma = 0.90

perceptualFontContrast :: Float
perceptualFontContrast = 0.45

oceanWindBase :: Float
oceanWindBase = 5.0
