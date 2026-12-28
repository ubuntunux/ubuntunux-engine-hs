{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | GPU buffers, 2D/3D LUTs, samplers, compute stages, and translucent pipelines
-- for `EnvironmentScenePass` (`Phase 7-D`).
module Ubx.Render.Vk.EnvSceneSetup
  ( SkyCompositeUniform (..)
  , FogLightGpu (..)
  , TranslucentDrawRef (..)
  , EnvGpuResources (..)
  , createEnvGpuResources
  , destroyEnvGpuResources
  )
where

import Data.Bits ((.|.))
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4, Vec4)
import Ubx.Render.Phase7dShaders (Phase7dCoreBinaries (..))
import Ubx.Render.Vk.Arena (MeshArenaSlice)
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , destroyComputeStage
  , writeCsSampled
  , writeCsSampledWithLayout
  , writeCsSsbo
  , writeCsStorageImg
  , writeCsUbo
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.TranslucentPipe
  ( ForwardTranslucentPipe (..)
  , createForwardTranslucentPipe
  , destroyForwardTranslucentPipe
  )
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..), createImage3D, destroyImage3D)
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

-- | 144-byte uniform matching `glsl/atmosphere/atmo_sky_composite.comp`.
data SkyCompositeUniform = SkyCompositeUniform
  { scuInvViewProjCamRel :: !Mat4
  , scuSunDirIntensity :: !Vec4
  , scuMoonDirIntensity :: !Vec4
  , scuSkyParams :: !Vec4
  , scuScreenSizeInv :: !Vec4
  , scuCameraParams :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable SkyCompositeUniform where
  sizeOf _ = 144
  alignment _ = 4
  peek p =
    SkyCompositeUniform
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 80
      <*> peekByteOff p 96
      <*> peekByteOff p 112
      <*> peekByteOff p 128
  poke p u = do
    pokeByteOff p 0 u.scuInvViewProjCamRel
    pokeByteOff p 64 u.scuSunDirIntensity
    pokeByteOff p 80 u.scuMoonDirIntensity
    pokeByteOff p 96 u.scuSkyParams
    pokeByteOff p 112 u.scuScreenSizeInv
    pokeByteOff p 128 u.scuCameraParams

-- | 32-byte point light entry matching `glsl/volumetrics/froxel_inject.comp`.
data FogLightGpu = FogLightGpu
  { flgPositionRadius :: !Vec4
  , flgColorIntensity :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable FogLightGpu where
  sizeOf _ = 32
  alignment _ = 4
  peek p = FogLightGpu <$> peekByteOff p 0 <*> peekByteOff p 16
  poke p l = do
    pokeByteOff p 0 l.flgPositionRadius
    pokeByteOff p 16 l.flgColorIntensity

data TranslucentDrawRef = TranslucentDrawRef
  { tdrSlice :: !MeshArenaSlice
  , tdrInstanceIndex :: !Word32
  }
  deriving stock (Eq, Show)

data EnvGpuResources = EnvGpuResources
  { egrPool :: !Vk.DescriptorPool
  , egrLinearSampler :: !Vk.Sampler
  , egrNearestSampler :: !Vk.Sampler
  , egrTransmittanceLut :: !GpuImage
  , egrIrradianceLut :: !GpuImage
  , egrScatteringLut :: !GpuImage3D
  , egrFroxelRaw :: !GpuImage3D
  , egrFroxelIntegrated :: !GpuImage3D
  , egrOceanDisp :: !GpuImage
  , egrHdrMain :: !GpuImage
  , egrHdrOpaqueCopy :: !GpuImage
  , egrSkyUbo :: !GpuBuffer
  , egrFogLightsSsbo :: !GpuBuffer
  , egrTransStage :: !ComputeStage
  , egrIrrStage :: !ComputeStage
  , egrScatStage :: !ComputeStage
  , egrFroxInjStage :: !ComputeStage
  , egrFroxIntStage :: !ComputeStage
  , egrOceanStage :: !ComputeStage
  , egrSkyCompStage :: !ComputeStage
  , egrWaterSet1Layout :: !Vk.DescriptorSetLayout
  , egrWaterSet1 :: !Vk.DescriptorSet
  , egrWaterPipe :: !ForwardTranslucentPipe
  , egrFxPipe :: !ForwardTranslucentPipe
  }

makeSampler :: Vk.Device -> Vk.Filter -> Vk.SamplerAddressMode -> IO Vk.Sampler
makeSampler dev flt mode =
  Vk.createSampler
    dev
    ( zero
        { Vk.magFilter = flt
        , Vk.minFilter = flt
        , Vk.addressModeU = mode
        , Vk.addressModeV = mode
        , Vk.addressModeW = mode
        }
    )
    Nothing

createEnvGpuResources ::
  VkContext ->
  Word32 ->
  Word32 ->
  Vk.DescriptorSetLayout ->
  Vk.ImageView ->
  Vk.ImageView ->
  Vk.ImageView ->
  Phase7dCoreBinaries ->
  IO EnvGpuResources
createEnvGpuResources ctx w h bindlessDsl depthView albedoView normalView sh = do
  let dev = ctx.vcDevice
  linSmp <- makeSampler dev Vk.FILTER_LINEAR Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
  nearSmp <- makeSampler dev Vk.FILTER_NEAREST Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
  let pSizes =
        V.fromList
          [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 2
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 2
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 16
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 8
          ]
  pool <- Vk.createDescriptorPool dev (zero {Vk.maxSets = 8, Vk.poolSizes = pSizes}) Nothing
  let f16 = Vk.FORMAT_R16G16B16A16_SFLOAT
      uLut =
        Vk.IMAGE_USAGE_STORAGE_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
      uHdr =
        uLut
          .|. Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      asp = Vk.IMAGE_ASPECT_COLOR_BIT
  transLut <- createImage2D ctx 256 64 f16 uLut asp
  irrLut <- createImage2D ctx 64 16 f16 uLut asp
  scatLut <- createImage3D ctx 32 32 32 f16 uLut
  froxRaw <- createImage3D ctx 80 45 32 f16 uLut
  froxInt <- createImage3D ctx 80 45 32 f16 uLut
  oceanDisp <- createImage2D ctx 128 128 f16 uLut asp
  hdrMain <- createImage2D ctx w h f16 uHdr asp
  hdrCopy <- createImage2D ctx w h f16 uHdr asp
  let host = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  skyUbo <- createBuffer ctx 144 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT host
  fogSsbo <- createBuffer ctx (16 * 32) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT host

  let tImg = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
      tSmp = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
      tUbo = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
      tSsbo = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER

  transSt <- createComputeStage dev pool [(0, tImg)] 48 sh.p7dAtmoTransmittance "main"
  writeCsStorageImg dev transSt.csDescSet 0 transLut.giView

  irrSt <- createComputeStage dev pool [(0, tSmp), (1, tImg)] 32 sh.p7dAtmoIrradiance "main"
  writeCsSampled dev irrSt.csDescSet 0 linSmp transLut.giView
  writeCsStorageImg dev irrSt.csDescSet 1 irrLut.giView

  scatSt <-
    createComputeStage dev pool [(0, tSmp), (1, tSmp), (2, tImg)] 48 sh.p7dAtmoScattering "main"
  writeCsSampled dev scatSt.csDescSet 0 linSmp transLut.giView
  writeCsSampled dev scatSt.csDescSet 1 linSmp irrLut.giView
  writeCsStorageImg dev scatSt.csDescSet 2 scatLut.gi3View

  froxInjSt <- createComputeStage dev pool [(0, tSsbo), (1, tImg)] 64 sh.p7dFroxelInject "main"
  writeCsSsbo dev froxInjSt.csDescSet 0 fogSsbo.gbBuffer
  writeCsStorageImg dev froxInjSt.csDescSet 1 froxRaw.gi3View

  froxIntSt <- createComputeStage dev pool [(0, tSmp), (1, tImg)] 16 sh.p7dFroxelIntegrate "main"
  writeCsSampled dev froxIntSt.csDescSet 0 linSmp froxRaw.gi3View
  writeCsStorageImg dev froxIntSt.csDescSet 1 froxInt.gi3View

  oceanSt <- createComputeStage dev pool [(0, tImg)] 32 sh.p7dFftOceanSpectrum "main"
  writeCsStorageImg dev oceanSt.csDescSet 0 oceanDisp.giView

  skySt <-
    createComputeStage
      dev
      pool
      [ (0, tUbo)
      , (1, tSmp)
      , (2, tSmp)
      , (3, tSmp)
      , (4, tSmp)
      , (5, tSmp)
      , (6, tSmp)
      , (7, tSmp)
      , (8, tImg)
      ]
      0
      sh.p7dAtmoSkyComposite
      "main"
  writeCsUbo dev skySt.csDescSet 0 skyUbo.gbBuffer
  writeCsSampled dev skySt.csDescSet 1 linSmp transLut.giView
  writeCsSampled dev skySt.csDescSet 2 linSmp irrLut.giView
  writeCsSampled dev skySt.csDescSet 3 linSmp scatLut.gi3View
  writeCsSampled dev skySt.csDescSet 4 linSmp froxInt.gi3View
  writeCsSampled dev skySt.csDescSet 5 nearSmp depthView
  writeCsSampled dev skySt.csDescSet 6 nearSmp albedoView
  writeCsSampled dev skySt.csDescSet 7 nearSmp normalView
  writeCsStorageImg dev skySt.csDescSet 8 hdrMain.giView

  let wBindings =
        V.fromList
          [ zero
              { Vk.binding = 0
              , Vk.descriptorType = tSmp
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT
              }
          , zero
              { Vk.binding = 1
              , Vk.descriptorType = tSmp
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
              }
          , zero
              { Vk.binding = 2
              , Vk.descriptorType = tSmp
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
              }
          ]
  wDsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = wBindings}) Nothing
  wSet <-
    V.head
      <$> Vk.allocateDescriptorSets
        dev
        (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton wDsl})
  writeCsSampled dev wSet 0 linSmp oceanDisp.giView
  writeCsSampled dev wSet 1 linSmp hdrCopy.giView
  writeCsSampledWithLayout dev wSet 2 nearSmp depthView Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL

  wPipe <- createForwardTranslucentPipe dev [bindlessDsl, wDsl] sh.p7dWater False
  fxPipe <- createForwardTranslucentPipe dev [bindlessDsl] sh.p7dStylizedFx True

  pure $
    EnvGpuResources
      { egrPool = pool
      , egrLinearSampler = linSmp
      , egrNearestSampler = nearSmp
      , egrTransmittanceLut = transLut
      , egrIrradianceLut = irrLut
      , egrScatteringLut = scatLut
      , egrFroxelRaw = froxRaw
      , egrFroxelIntegrated = froxInt
      , egrOceanDisp = oceanDisp
      , egrHdrMain = hdrMain
      , egrHdrOpaqueCopy = hdrCopy
      , egrSkyUbo = skyUbo
      , egrFogLightsSsbo = fogSsbo
      , egrTransStage = transSt
      , egrIrrStage = irrSt
      , egrScatStage = scatSt
      , egrFroxInjStage = froxInjSt
      , egrFroxIntStage = froxIntSt
      , egrOceanStage = oceanSt
      , egrSkyCompStage = skySt
      , egrWaterSet1Layout = wDsl
      , egrWaterSet1 = wSet
      , egrWaterPipe = wPipe
      , egrFxPipe = fxPipe
      }

destroyEnvGpuResources :: VkContext -> EnvGpuResources -> IO ()
destroyEnvGpuResources ctx e = do
  let dev = ctx.vcDevice
  destroyForwardTranslucentPipe dev e.egrFxPipe
  destroyForwardTranslucentPipe dev e.egrWaterPipe
  Vk.destroyDescriptorSetLayout dev e.egrWaterSet1Layout Nothing
  mapM_
    (destroyComputeStage dev)
    [ e.egrSkyCompStage
    , e.egrOceanStage
    , e.egrFroxIntStage
    , e.egrFroxInjStage
    , e.egrScatStage
    , e.egrIrrStage
    , e.egrTransStage
    ]
  destroyBuffer ctx e.egrFogLightsSsbo
  destroyBuffer ctx e.egrSkyUbo
  destroyImage ctx e.egrHdrOpaqueCopy
  destroyImage ctx e.egrHdrMain
  destroyImage ctx e.egrOceanDisp
  destroyImage3D ctx e.egrFroxelIntegrated
  destroyImage3D ctx e.egrFroxelRaw
  destroyImage3D ctx e.egrScatteringLut
  destroyImage ctx e.egrIrradianceLut
  destroyImage ctx e.egrTransmittanceLut
  Vk.destroyDescriptorPool dev e.egrPool Nothing
  Vk.destroySampler dev e.egrNearestSampler Nothing
  Vk.destroySampler dev e.egrLinearSampler Nothing
