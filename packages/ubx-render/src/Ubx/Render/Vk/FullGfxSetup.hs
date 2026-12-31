{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Full Vulkan 1.3 resource bundle backing the unified `StoneAge Ultra` `FullGraphicsRuntime`.
module Ubx.Render.Vk.FullGfxSetup
  ( FullGfxHandles (..)
  , createFullGfxHandles
  , createFullGfxHandlesWithTerrain
  , destroyFullGfxHandles
  )
where

import Control.Monad (forM_)
import Data.Bits ((.|.))
import Data.IORef (newIORef)
import Data.Vector qualified as V
import Data.Word (Word32)
import Ubx.Render.MeshAssets (LoadedMeshData)
import Ubx.Render.Phase7bShaders (Phase7bCoreBinaries (..))
import Ubx.Render.Phase7cShaders (Phase7cCoreBinaries (..))
import Ubx.Render.Phase7dShaders (Phase7dCoreBinaries (..))
import Ubx.Render.UltraShaders (UltraShaderBundle (..))
import Ubx.Render.Vk.AovPass (createAovInspectorPass)
import Ubx.Render.Vk.Arena (createGeometryArena)
import Ubx.Render.Vk.Bindless
  ( GlobalBindlessTable (..)
  , createGlobalBindlessTable
  , registerBindlessTexture
  )
import Ubx.Render.Vk.CelestialAssets (CelestialGpuAssets (..), loadCelestialGpuAssets)
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , writeCsSampled
  , writeCsSampledWithLayout
  , writeCsSsbo
  , writeCsStorageImg
  , writeCsUbo
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.CubeImage (CubeImage (..))
import Ubx.Render.Vk.FullGfxHandles
  ( FullGfxHandles (..)
  , destroyFullGfxHandles
  , loadGBufPairOrStd
  , makeSampler
  )
import Ubx.Render.Vk.FullGfxMeshes (buildProceduralTextures, uploadShowcaseMeshesWithTerrain)
import Ubx.Render.Vk.FullGfxTypes (GpuImageMipChain (..))
import Ubx.Render.Vk.GBufferTargets
  ( GBufferTargets (..)
  , createGBufferPipe
  , createGBufferPipeWithAttrs
  , createGBufferTargets
  , oneShotGb
  )
import Ubx.Render.Vk.IblProbe (DynamicCubemapIbl (..), createDynamicCubemapIbl)
import Ubx.Render.Vk.IfftOceanPass (IfftOceanResources (..), createIfftOceanResources)
import Ubx.Render.Vk.ParticlesOverlayPass (createParticlesOverlayResources)
import Ubx.Render.Vk.ParticlesOverlayTypes (ParticlesOverlayResources (..))
import Ubx.Render.Vk.PostFxSetup
  ( PostFxResources (..)
  , createImage2DMips
  , createPostFxResources
  , hdrMip0View
  )
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..), createBuffer, createImage2D)
import Ubx.Render.Vk.ShadowAtlasPass (ShadowAtlasResources (..), createShadowAtlasResources)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Ubx.Render.Vk.TranslucentPipe (createForwardTranslucentPipe)
import Ubx.Render.Vk.UiComponentPipe (createUiComponentPipe)
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..), createImage3D)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

createFullGfxHandles ::
  VkContext ->
  Bool ->
  FilePath ->
  Word32 ->
  Word32 ->
  Float ->
  Vk.Format ->
  UltraShaderBundle ->
  IO FullGfxHandles
createFullGfxHandles ctx ownsCtx projectRoot dispW dispH rawScale presentFmt sh =
  createFullGfxHandlesWithTerrain ctx ownsCtx projectRoot dispW dispH rawScale presentFmt sh Nothing

createFullGfxHandlesWithTerrain ::
  VkContext ->
  Bool ->
  FilePath ->
  Word32 ->
  Word32 ->
  Float ->
  Vk.Format ->
  UltraShaderBundle ->
  Maybe LoadedMeshData ->
  IO FullGfxHandles
createFullGfxHandlesWithTerrain ctx ownsCtx projectRoot dispW dispH rawScale presentFmt sh mTerrain = do
  let dev = ctx.vcDevice
      sc = max 0.5 (min 1.0 rawScale)
      intW = max 64 (round (fromIntegral (max 64 dispW) * sc))
      intH = max 64 (round (fromIntegral (max 64 dispH) * sc))
      f16 = Vk.FORMAT_R16G16B16A16_SFLOAT
      u8 = Vk.FORMAT_R8G8B8A8_UNORM
      asp = Vk.IMAGE_ASPECT_COLOR_BIT
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
      uLut = Vk.IMAGE_USAGE_STORAGE_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
      uVolRw = uLut .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      tUbo = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
      tSsbo = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
      tSmp = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
      tImg = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE

  linSmp <- makeSampler dev Vk.FILTER_LINEAR Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
  nearSmp <- makeSampler dev Vk.FILTER_NEAREST Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
  repSmp <- makeSampler dev Vk.FILTER_LINEAR Vk.SAMPLER_ADDRESS_MODE_REPEAT

  arena <- createGeometryArena ctx 131072 393216
  meshes <- uploadShowcaseMeshesWithTerrain ctx projectRoot mTerrain arena
  bindless <- createGlobalBindlessTable ctx 512 128 256
  forM_ buildProceduralTextures $ \(tw, th, bytes) ->
    registerBindlessTexture ctx bindless tw th bytes

  gbuf <- createGBufferTargets ctx intW intH
  triPair <-
    loadGBufPairOrStd
      sh.usbSpirvDir
      projectRoot
      "gbuffer_triplanar"
      "slang/passes/gbuffer_triplanar.slang"
      sh.usbP7b.p7bStandard
  landPair <-
    loadGBufPairOrStd
      sh.usbSpirvDir
      projectRoot
      "gbuffer_landscape_cdlod"
      "slang/passes/gbuffer_landscape_cdlod.slang"
      sh.usbP7b.p7bStandard
  facePair <-
    loadGBufPairOrStd
      sh.usbSpirvDir
      projectRoot
      "gbuffer_character_face"
      "slang/passes/gbuffer_character_face.slang"
      sh.usbP7b.p7bStandard
  gbStd <- createGBufferPipe dev bindless.gbtSetLayout sh.usbP7b.p7bStandard
  gbSkin <- createGBufferPipe dev bindless.gbtSetLayout sh.usbGbufferSkinnedUltra
  gbTri <-
    createGBufferPipeWithAttrs
      dev
      bindless.gbtSetLayout
      [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
      , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
      ]
      triPair
  gbLand <-
    createGBufferPipeWithAttrs
      dev
      bindless.gbtSetLayout
      [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
      , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
      , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
      , Vk.VertexInputAttributeDescription 3 0 Vk.FORMAT_R32G32B32A32_SFLOAT 0
      ]
      landPair
  gbFol <- createGBufferPipe dev bindless.gbtSetLayout sh.usbP7b.p7bFoliage
  gbFace <- createGBufferPipe dev bindless.gbtSetLayout facePair

  -- Hi-Z pyramid starts at half internal res matching `generate_min_z.comp` 2x2 reduction.
  let hizW = max 1 (intW `div` 2)
      hizH = max 1 (intH `div` 2)
  hiz <- createImage2DMips ctx hizW hizH 7 Vk.FORMAT_R32_SFLOAT uLut asp
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 32
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize tUbo 12
                , Vk.DescriptorPoolSize tSsbo 14
                , Vk.DescriptorPoolSize tSmp 64
                , Vk.DescriptorPoolSize tImg 32
                ]
          }
      )
      Nothing

  let minzSrcViews = gbuf.gbtDepth.giView : init hiz.gimcMipViews
      minzPairs = zip minzSrcViews hiz.gimcMipViews
  minzStages <-
    mapM
      ( \(sv, dv) -> do
          st <- createComputeStage dev pool [(0, tSmp), (1, tImg)] 16 (fst sh.usbP7b.p7bGenerateMinZ) "main"
          writeCsSampledWithLayout dev st.csDescSet 0 nearSmp sv Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
          writeCsStorageImg dev st.csDescSet 1 dv
          pure st
      )
      minzPairs

  cullCamUbo <- createBuffer ctx 160 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  indirectBuf <-
    createBuffer
      ctx
      (512 * 20)
      (Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT .|. Vk.BUFFER_USAGE_INDIRECT_BUFFER_BIT)
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  countBuf <-
    createBuffer
      ctx
      16
      ( Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_INDIRECT_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT
          .|. Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      )
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  countRb <- createBuffer ctx 16 Vk.BUFFER_USAGE_TRANSFER_DST_BIT hv
  cullSt <-
    createComputeStage
      dev
      pool
      [(0, tSsbo), (1, tSmp), (2, tSsbo), (3, tSsbo), (4, tUbo)]
      32
      sh.usbHizCullUltra
      "main"
  writeCsSsbo dev cullSt.csDescSet 0 bindless.gbtInstanceSsbo.gbBuffer
  writeCsSampled dev cullSt.csDescSet 1 nearSmp hiz.gimcFullView
  writeCsSsbo dev cullSt.csDescSet 2 indirectBuf.gbBuffer
  writeCsSsbo dev cullSt.csDescSet 3 countBuf.gbBuffer
  writeCsUbo dev cullSt.csDescSet 4 cullCamUbo.gbBuffer

  shadows <- createShadowAtlasResources ctx bindless.gbtSetLayout sh.usbShadowDepthUltra
  ocean <- createIfftOceanResources ctx sh.usbFftOceanInit sh.usbFftOceanButterfly
  ibl <-
    createDynamicCubemapIbl
      ctx
      64
      32
      64
      sh.usbP7c.p7cBlendCube
      sh.usbP7c.p7cConvolveCube
      sh.usbP7c.p7cPrefilterCube

  brdfLut <- createImage2D ctx 256 256 f16 uLut asp
  brdfSt <- createComputeStage dev pool [(0, tImg)] 0 sh.usbBrdfLut "main"
  writeCsStorageImg dev brdfSt.csDescSet 0 brdfLut.giView

  atmoTrans <- createImage2D ctx 256 64 f16 uLut asp
  atmoIrr <- createImage2D ctx 64 16 f16 uLut asp
  atmoScat <- createImage3D ctx 32 32 32 f16 uLut
  atmoMulti <- createImage2D ctx 32 32 f16 uLut asp
  atmoTransSt <- createComputeStage dev pool [(0, tImg)] 48 sh.usbP7d.p7dAtmoTransmittance "main"
  writeCsStorageImg dev atmoTransSt.csDescSet 0 atmoTrans.giView
  atmoIrrSt <-
    createComputeStage dev pool [(0, tSmp), (1, tImg)] 32 sh.usbP7d.p7dAtmoIrradiance "main"
  writeCsSampled dev atmoIrrSt.csDescSet 0 linSmp atmoTrans.giView
  writeCsStorageImg dev atmoIrrSt.csDescSet 1 atmoIrr.giView
  atmoScatSt <-
    createComputeStage dev pool [(0, tSmp), (1, tSmp), (2, tImg)] 48 sh.usbP7d.p7dAtmoScattering "main"
  writeCsSampled dev atmoScatSt.csDescSet 0 linSmp atmoTrans.giView
  writeCsSampled dev atmoScatSt.csDescSet 1 linSmp atmoIrr.giView
  writeCsStorageImg dev atmoScatSt.csDescSet 2 atmoScat.gi3View
  atmoMultiSt <-
    createComputeStage dev pool [(0, tSmp), (1, tSmp), (2, tImg)] 0 sh.usbAtmoMultiScatter "main"
  writeCsSampled dev atmoMultiSt.csDescSet 0 linSmp atmoTrans.giView
  writeCsSampled dev atmoMultiSt.csDescSet 1 linSmp atmoIrr.giView
  writeCsStorageImg dev atmoMultiSt.csDescSet 2 atmoMulti.giView

  decalCamUbo <- createBuffer ctx 64 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  decalSsbo <- createBuffer ctx (16 * 96) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  giCamUbo <- createBuffer ctx 192 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  decalSt <-
    createComputeStage
      dev
      pool
      [(0, tUbo), (1, tSsbo), (2, tSmp), (3, tSmp), (4, tImg), (5, tImg)]
      32
      sh.usbP7c.p7cDecal
      "main"
  writeCsUbo dev decalSt.csDescSet 0 decalCamUbo.gbBuffer
  writeCsSsbo dev decalSt.csDescSet 1 decalSsbo.gbBuffer
  writeCsSampled dev decalSt.csDescSet 2 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev decalSt.csDescSet 3 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev decalSt.csDescSet 4 gbuf.gbtRt0Albedo.giView
  writeCsStorageImg dev decalSt.csDescSet 5 gbuf.gbtRt1Material.giView

  gtaoImg <- createImage2D ctx intW intH u8 uLut asp
  ssrImg <- createImage2D ctx intW intH u8 uLut asp
  ssgiImg <- createImage2D ctx intW intH u8 uLut asp
  gtaoSt <-
    createComputeStage dev pool [(0, tUbo), (1, tSmp), (2, tSmp), (3, tImg)] 32 sh.usbP7c.p7cGtao "main"
  writeCsUbo dev gtaoSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev gtaoSt.csDescSet 1 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev gtaoSt.csDescSet 2 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev gtaoSt.csDescSet 3 gtaoImg.giView
  ssrSt <-
    createComputeStage
      dev
      pool
      [(0, tUbo), (1, tSmp), (2, tSmp), (3, tSmp), (4, tSmp), (5, tImg)]
      32
      sh.usbP7c.p7cSsr
      "main"
  writeCsUbo dev ssrSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev ssrSt.csDescSet 1 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev ssrSt.csDescSet 2 nearSmp gbuf.gbtRt0Albedo.giView
  writeCsSampled dev ssrSt.csDescSet 3 nearSmp gbuf.gbtRt1Material.giView
  writeCsSampled dev ssrSt.csDescSet 4 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev ssrSt.csDescSet 5 ssrImg.giView
  ssgiSt <-
    createComputeStage
      dev
      pool
      [(0, tUbo), (1, tSmp), (2, tSmp), (3, tSmp), (4, tImg)]
      32
      sh.usbP7c.p7cSsgi
      "main"
  writeCsUbo dev ssgiSt.csDescSet 0 giCamUbo.gbBuffer
  writeCsSampled dev ssgiSt.csDescSet 1 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev ssgiSt.csDescSet 2 nearSmp gbuf.gbtRt0Albedo.giView
  writeCsSampled dev ssgiSt.csDescSet 3 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev ssgiSt.csDescSet 4 ssgiImg.giView

  clusterCamUbo <- createBuffer ctx 160 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  clusterGridSsbo <-
    createBuffer
      ctx
      (16 * 9 * 16 * 33 * 4)
      Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  lightSsbo <- createBuffer ctx (64 * 48) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  clusterSt <-
    createComputeStage dev pool [(0, tUbo), (1, tSsbo), (2, tSsbo)] 0 sh.usbClusterCullLights "main"
  writeCsUbo dev clusterSt.csDescSet 0 clusterCamUbo.gbBuffer
  writeCsSsbo dev clusterSt.csDescSet 1 lightSsbo.gbBuffer
  writeCsSsbo dev clusterSt.csDescSet 2 clusterGridSsbo.gbBuffer

  litUbo <- createBuffer ctx 720 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  litImg <- createImage2D ctx intW intH f16 uLut asp
  let litBinds = [(0, tUbo), (1, tSsbo), (2, tSsbo)] <> [(i, tSmp) | i <- [3 .. 14 :: Word32]] <> [(15, tImg)]
  litSt <- createComputeStage dev pool litBinds 0 sh.usbDeferredLightingUltra "main"
  writeCsUbo dev litSt.csDescSet 0 litUbo.gbBuffer
  writeCsSsbo dev litSt.csDescSet 1 lightSsbo.gbBuffer
  writeCsSsbo dev litSt.csDescSet 2 clusterGridSsbo.gbBuffer
  writeCsSampled dev litSt.csDescSet 3 nearSmp gbuf.gbtRt0Albedo.giView
  writeCsSampled dev litSt.csDescSet 4 nearSmp gbuf.gbtRt1Material.giView
  writeCsSampled dev litSt.csDescSet 5 nearSmp gbuf.gbtRt2Normal.giView
  writeCsSampled dev litSt.csDescSet 6 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev litSt.csDescSet 7 nearSmp gtaoImg.giView
  writeCsSampled dev litSt.csDescSet 8 nearSmp ssrImg.giView
  writeCsSampled dev litSt.csDescSet 9 nearSmp ssgiImg.giView
  writeCsSampled dev litSt.csDescSet 10 ibl.iblSampler ibl.iblIrradiance.ciCubeView
  writeCsSampled dev litSt.csDescSet 11 ibl.iblSampler ibl.iblPrefilter.ciCubeView
  writeCsSampled dev litSt.csDescSet 12 linSmp brdfLut.giView
  writeCsSampled dev litSt.csDescSet 13 nearSmp shadows.sarCsmAtlas.giView
  writeCsSampled dev litSt.csDescSet 14 nearSmp shadows.sarDpsmAtlas.giView
  writeCsStorageImg dev litSt.csDescSet 15 litImg.giView

  froxelUbo <- createBuffer ctx 544 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  fogLightSsbo <- createBuffer ctx (32 * 32) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  froxRaw <- createImage3D ctx 80 45 32 f16 uVolRw
  froxHist <- createImage3D ctx 80 45 32 f16 uVolRw
  froxInt <- createImage3D ctx 80 45 32 f16 uLut
  froxInjSt <-
    createComputeStage
      dev
      pool
      [(0, tUbo), (1, tSsbo), (2, tSmp), (3, tSmp), (4, tSmp), (5, tImg)]
      0
      sh.usbFroxelInjectUltra
      "main"
  writeCsUbo dev froxInjSt.csDescSet 0 froxelUbo.gbBuffer
  writeCsSsbo dev froxInjSt.csDescSet 1 fogLightSsbo.gbBuffer
  writeCsSampled dev froxInjSt.csDescSet 2 nearSmp shadows.sarCsmAtlas.giView
  writeCsSampled dev froxInjSt.csDescSet 3 nearSmp shadows.sarDpsmAtlas.giView
  writeCsSampled dev froxInjSt.csDescSet 4 linSmp froxHist.gi3View
  writeCsStorageImg dev froxInjSt.csDescSet 5 froxRaw.gi3View
  froxIntSt <-
    createComputeStage dev pool [(0, tSmp), (1, tImg)] 16 sh.usbP7d.p7dFroxelIntegrate "main"
  writeCsSampled dev froxIntSt.csDescSet 0 linSmp froxRaw.gi3View
  writeCsStorageImg dev froxIntSt.csDescSet 1 froxInt.gi3View

  postFx <- createPostFxResources ctx intW intH dispW dispH gbuf sh
  celestial <- loadCelestialGpuAssets ctx projectRoot
  skyUbo <- createBuffer ctx 144 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  atmoCompSt <-
    createComputeStage
      dev
      pool
      ( [(0, tUbo)]
          <> [(i, tSmp) | i <- [1 .. 7 :: Word32]]
          <> [(8, tImg)]
          <> [(i, tSmp) | i <- [9 .. 12 :: Word32]]
      )
      64
      sh.usbAtmoUltraComposite
      "main"
  let transView = maybe atmoTrans.giView (.giView) celestial.cgaTransmittance
      irrView = maybe atmoIrr.giView (.giView) celestial.cgaIrradiance
      scatView = maybe atmoScat.gi3View (.gi3View) celestial.cgaScattering
  writeCsUbo dev atmoCompSt.csDescSet 0 skyUbo.gbBuffer
  writeCsSampled dev atmoCompSt.csDescSet 1 linSmp transView
  writeCsSampled dev atmoCompSt.csDescSet 2 linSmp irrView
  writeCsSampled dev atmoCompSt.csDescSet 3 linSmp scatView
  writeCsSampled dev atmoCompSt.csDescSet 4 linSmp froxInt.gi3View
  writeCsSampled dev atmoCompSt.csDescSet 5 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev atmoCompSt.csDescSet 6 nearSmp litImg.giView
  writeCsSampled dev atmoCompSt.csDescSet 7 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev atmoCompSt.csDescSet 8 (hdrMip0View postFx.pfrHdrInternal)
  writeCsSampled dev atmoCompSt.csDescSet 9 linSmp atmoMulti.giView
  writeCsSampled dev atmoCompSt.csDescSet 10 repSmp celestial.cgaCloud3d.gi3View
  writeCsSampled dev atmoCompSt.csDescSet 11 linSmp celestial.cgaMoon.giView
  writeCsSampled dev atmoCompSt.csDescSet 12 repSmp celestial.cgaMilkyWay.giView

  let wBinds =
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
          , zero
              { Vk.binding = 3
              , Vk.descriptorType = tSmp
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
              }
          , zero
              { Vk.binding = 4
              , Vk.descriptorType = tSmp
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
              }
          ]
  wDsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = wBinds}) Nothing
  wSet <-
    V.head
      <$> Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton wDsl})
  writeCsSampled dev wSet 0 repSmp ocean.iorDispFoam.giView
  writeCsSampled dev wSet 1 repSmp ocean.iorNormalVar.giView
  writeCsSampled dev wSet 2 linSmp postFx.pfrHdrOpaqueCopy.giView
  writeCsSampledWithLayout
    dev
    wSet
    3
    nearSmp
    gbuf.gbtDepth.giView
    Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
  writeCsSampled dev wSet 4 ibl.iblSampler ibl.iblPrefilter.ciCubeView

  wPipe <- createForwardTranslucentPipe dev [bindless.gbtSetLayout, wDsl] sh.usbWaterUltra False
  fxPipe <- createForwardTranslucentPipe dev [bindless.gbtSetLayout] sh.usbP7d.p7dStylizedFx True
  partOv <- createParticlesOverlayResources ctx dispW dispH presentFmt postFx.pfrLdrFinal.giView sh
  uiComp <- createUiComponentPipe ctx sh.usbUiComponent dispW dispH
  uiPending <- newIORef ([], [])
  aov <- createAovInspectorPass ctx sh.usbAovInspector dispW dispH
  qp <-
    Vk.createQueryPool dev (zero {Vk.queryType = Vk.QUERY_TYPE_TIMESTAMP, Vk.queryCount = 16}) Nothing

  -- Initialize read-only history & fallback images so Frame 0 passes VVL 0/0.
  oneShotGb ctx $ \cmd -> do
    let initRd img mips =
          forM_ [0 .. mips - 1] $ \lvl ->
            cmdImageBarrier2Ex
              cmd
              img
              asp
              lvl
              1
              0
              1
              Vk.QUEUE_FAMILY_IGNORED
              Vk.QUEUE_FAMILY_IGNORED
              Vk.IMAGE_LAYOUT_UNDEFINED
              Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
              Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
              zero
              Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
              Vk13.ACCESS_2_SHADER_READ_BIT
    initRd hiz.gimcImage hiz.gimcMipLevels
    initRd froxHist.gi3Image 1
    initRd partOv.porHudImg.giImage 1

  pure $
    FullGfxHandles
      ctx
      ownsCtx
      intW
      intH
      dispW
      dispH
      pool
      linSmp
      nearSmp
      repSmp
      arena
      meshes
      bindless
      gbuf
      gbStd
      gbSkin
      gbTri
      gbLand
      gbFol
      gbFace
      hiz
      minzStages
      cullCamUbo
      indirectBuf
      countBuf
      countRb
      cullSt
      shadows
      ocean
      ibl
      brdfLut
      brdfSt
      atmoTrans
      atmoIrr
      atmoScat
      atmoMulti
      atmoTransSt
      atmoIrrSt
      atmoScatSt
      atmoMultiSt
      atmoCompSt
      skyUbo
      decalCamUbo
      decalSsbo
      giCamUbo
      decalSt
      gtaoImg
      ssrImg
      ssgiImg
      gtaoSt
      ssrSt
      ssgiSt
      clusterCamUbo
      clusterGridSsbo
      lightSsbo
      clusterSt
      litUbo
      litImg
      litSt
      froxelUbo
      fogLightSsbo
      froxRaw
      froxHist
      froxInt
      froxInjSt
      froxIntSt
      wDsl
      wSet
      wPipe
      fxPipe
      postFx
      partOv
      uiComp
      uiPending
      celestial
      aov
      qp
