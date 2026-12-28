{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Descriptor pool, GPU buffers/images, and compute-stage wiring for `DeferredLightingPass` (`Phase 7-C`).
module Ubx.Render.Vk.DeferredSetup
  ( GiCameraUbo (..)
  , DeferredComputeResources (..)
  , createDeferredComputeResources
  , createDeferredComputeResourcesWithFormat
  , barrierColor2
  , destroyDeferredComputeResources
  )
where

import Data.Bits ((.|.))
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4)
import Ubx.Render.Phase7cShaders (Phase7cCoreBinaries (..))
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , destroyComputeStage
  , writeCsSampled
  , writeCsSsbo
  , writeCsStorageImg
  , writeCsUbo
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.CubeImage (CubeImage (..))
import Ubx.Render.Vk.GBufferTargets (GBufferTargets (..))
import Ubx.Render.Vk.IblProbe (DynamicCubemapIbl (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

-- | 192-byte camera matrices UBO shared by GTAO, SSR, and SSGI compute passes.
data GiCameraUbo = GiCameraUbo
  { gcuViewCamRel :: !Mat4
  , gcuInvViewProjCamRel :: !Mat4
  , gcuViewProjCamRel :: !Mat4
  }
  deriving stock (Eq, Show)

instance Storable GiCameraUbo where
  sizeOf _ = 192
  alignment _ = 4
  peek p = GiCameraUbo <$> peekByteOff p 0 <*> peekByteOff p 64 <*> peekByteOff p 128
  poke p u = do
    pokeByteOff p 0 u.gcuViewCamRel
    pokeByteOff p 64 u.gcuInvViewProjCamRel
    pokeByteOff p 128 u.gcuViewProjCamRel

data DeferredComputeResources = DeferredComputeResources
  { dcrPool :: !Vk.DescriptorPool
  , dcrSampler :: !Vk.Sampler
  , dcrDecalCamUbo :: !GpuBuffer
  , dcrDecalSsbo :: !GpuBuffer
  , dcrGiCamUbo :: !GpuBuffer
  , dcrLitUbo :: !GpuBuffer
  , dcrLightSsbo :: !GpuBuffer
  , dcrGtaoImg :: !GpuImage
  , dcrSsrImg :: !GpuImage
  , dcrSsgiImg :: !GpuImage
  , dcrLitImg :: !GpuImage
  , dcrDecalStage :: !ComputeStage
  , dcrGtaoStage :: !ComputeStage
  , dcrSsrStage :: !ComputeStage
  , dcrSsgiStage :: !ComputeStage
  , dcrLitStage :: !ComputeStage
  }

createDeferredComputeResources ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  Int ->
  GBufferTargets ->
  DynamicCubemapIbl ->
  Phase7cCoreBinaries ->
  IO DeferredComputeResources
createDeferredComputeResources ctx w h maxDecals maxLights targets ibl sh =
  createDeferredComputeResourcesWithFormat
    ctx
    w
    h
    maxDecals
    maxLights
    targets
    ibl
    sh
    Vk.FORMAT_R8G8B8A8_UNORM
    False

createDeferredComputeResourcesWithFormat ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  Int ->
  GBufferTargets ->
  DynamicCubemapIbl ->
  Phase7cCoreBinaries ->
  Vk.Format ->
  Bool ->
  IO DeferredComputeResources
createDeferredComputeResourcesWithFormat ctx w h maxDecals maxLights targets ibl sh litFmt useHdr = do
  let dev = ctx.vcDevice
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_NEAREST
          , Vk.minFilter = Vk.FILTER_NEAREST
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          }
      )
      Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 5
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 5
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 2
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 24
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 6
                ]
          }
      )
      Nothing
  let host = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  decalCamUbo <- createBuffer ctx 64 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT host
  decalSsbo <-
    createBuffer ctx (fromIntegral (max 1 maxDecals * 96)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT host
  giCamUbo <- createBuffer ctx 192 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT host
  litUbo <- createBuffer ctx 240 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT host
  lightSsbo <-
    createBuffer ctx (fromIntegral (max 1 maxLights * 48)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT host

  let imgU = Vk.IMAGE_USAGE_STORAGE_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
  gtaoImg <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM imgU Vk.IMAGE_ASPECT_COLOR_BIT
  ssrImg <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM imgU Vk.IMAGE_ASPECT_COLOR_BIT
  ssgiImg <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM imgU Vk.IMAGE_ASPECT_COLOR_BIT
  litImg <- createImage2D ctx w h litFmt imgU Vk.IMAGE_ASPECT_COLOR_BIT

  let dtUbo = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
      dtSsbo = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
      dtSamp = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
      dtStor = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE

  decalSt <-
    createComputeStage
      dev
      pool
      [(0, dtUbo), (1, dtSsbo), (2, dtSamp), (3, dtSamp), (4, dtStor), (5, dtStor)]
      32
      sh.p7cDecal
      "main"
  let dsDec = decalSt.csDescSet
  writeCsUbo dev dsDec 0 decalCamUbo.gbBuffer
  writeCsSsbo dev dsDec 1 decalSsbo.gbBuffer
  writeCsSampled dev dsDec 2 sampler targets.gbtDepth.giView
  writeCsSampled dev dsDec 3 sampler targets.gbtRt2Normal.giView
  writeCsStorageImg dev dsDec 4 targets.gbtRt0Albedo.giView
  writeCsStorageImg dev dsDec 5 targets.gbtRt1Material.giView

  gtaoSt <-
    createComputeStage dev pool [(0, dtUbo), (1, dtSamp), (2, dtSamp), (3, dtStor)] 32 sh.p7cGtao "main"
  writeCsUbo dev gtaoSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev gtaoSt.csDescSet 1 sampler targets.gbtDepth.giView
  writeCsSampled dev gtaoSt.csDescSet 2 sampler targets.gbtRt2Normal.giView
  writeCsStorageImg dev gtaoSt.csDescSet 3 gtaoImg.giView

  ssrSt <-
    createComputeStage
      dev
      pool
      [(0, dtUbo), (1, dtSamp), (2, dtSamp), (3, dtSamp), (4, dtSamp), (5, dtStor)]
      32
      sh.p7cSsr
      "main"
  writeCsUbo dev ssrSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev ssrSt.csDescSet 1 sampler targets.gbtDepth.giView
  writeCsSampled dev ssrSt.csDescSet 2 sampler targets.gbtRt0Albedo.giView
  writeCsSampled dev ssrSt.csDescSet 3 sampler targets.gbtRt1Material.giView
  writeCsSampled dev ssrSt.csDescSet 4 sampler targets.gbtRt2Normal.giView
  writeCsStorageImg dev ssrSt.csDescSet 5 ssrImg.giView

  ssgiSt <-
    createComputeStage
      dev
      pool
      [(0, dtUbo), (1, dtSamp), (2, dtSamp), (3, dtSamp), (4, dtStor)]
      32
      sh.p7cSsgi
      "main"
  writeCsUbo dev ssgiSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev ssgiSt.csDescSet 1 sampler targets.gbtDepth.giView
  writeCsSampled dev ssgiSt.csDescSet 2 sampler targets.gbtRt0Albedo.giView
  writeCsSampled dev ssgiSt.csDescSet 3 sampler targets.gbtRt2Normal.giView
  writeCsStorageImg dev ssgiSt.csDescSet 4 ssgiImg.giView

  let litSpv = if useHdr then sh.p7cDeferredLitHdr else sh.p7cDeferredLit
  litSt <-
    createComputeStage
      dev
      pool
      [ (0, dtUbo)
      , (1, dtSsbo)
      , (2, dtSamp)
      , (3, dtSamp)
      , (4, dtSamp)
      , (5, dtSamp)
      , (6, dtSamp)
      , (7, dtSamp)
      , (8, dtSamp)
      , (9, dtSamp)
      , (10, dtSamp)
      , (11, dtStor)
      ]
      0
      litSpv
      "main"
  let dsLit = litSt.csDescSet
  writeCsUbo dev dsLit 0 litUbo.gbBuffer
  writeCsSsbo dev dsLit 1 lightSsbo.gbBuffer
  writeCsSampled dev dsLit 2 sampler targets.gbtRt0Albedo.giView
  writeCsSampled dev dsLit 3 sampler targets.gbtRt1Material.giView
  writeCsSampled dev dsLit 4 sampler targets.gbtRt2Normal.giView
  writeCsSampled dev dsLit 5 sampler targets.gbtDepth.giView
  writeCsSampled dev dsLit 6 sampler gtaoImg.giView
  writeCsSampled dev dsLit 7 sampler ssrImg.giView
  writeCsSampled dev dsLit 8 sampler ssgiImg.giView
  writeCsSampled dev dsLit 9 ibl.iblSampler ibl.iblIrradiance.ciCubeView
  writeCsSampled dev dsLit 10 ibl.iblSampler ibl.iblPrefilter.ciCubeView
  writeCsStorageImg dev dsLit 11 litImg.giView

  pure
    DeferredComputeResources
      { dcrPool = pool
      , dcrSampler = sampler
      , dcrDecalCamUbo = decalCamUbo
      , dcrDecalSsbo = decalSsbo
      , dcrGiCamUbo = giCamUbo
      , dcrLitUbo = litUbo
      , dcrLightSsbo = lightSsbo
      , dcrGtaoImg = gtaoImg
      , dcrSsrImg = ssrImg
      , dcrSsgiImg = ssgiImg
      , dcrLitImg = litImg
      , dcrDecalStage = decalSt
      , dcrGtaoStage = gtaoSt
      , dcrSsrStage = ssrSt
      , dcrSsgiStage = ssgiSt
      , dcrLitStage = litSt
      }

barrierColor2 ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  IO ()
barrierColor2 cmd img oldL newL dstAcc dstStage =
  cmdImageBarrier2Ex
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    oldL
    newL
    Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
    (Vk13.ACCESS_2_MEMORY_WRITE_BIT .|. Vk13.ACCESS_2_MEMORY_READ_BIT)
    dstStage
    dstAcc

destroyDeferredComputeResources :: VkContext -> DeferredComputeResources -> IO ()
destroyDeferredComputeResources ctx r = do
  let dev = ctx.vcDevice
  mapM_
    (destroyComputeStage dev)
    [r.dcrLitStage, r.dcrSsgiStage, r.dcrSsrStage, r.dcrGtaoStage, r.dcrDecalStage]
  mapM_ (destroyImage ctx) [r.dcrLitImg, r.dcrSsgiImg, r.dcrSsrImg, r.dcrGtaoImg]
  mapM_
    (destroyBuffer ctx)
    [r.dcrLightSsbo, r.dcrLitUbo, r.dcrGiCamUbo, r.dcrDecalSsbo, r.dcrDecalCamUbo]
  Vk.destroyDescriptorPool dev r.dcrPool Nothing
  Vk.destroySampler dev r.dcrSampler Nothing
