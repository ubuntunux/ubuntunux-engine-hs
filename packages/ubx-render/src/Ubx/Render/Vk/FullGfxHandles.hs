{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | `FullGfxHandles` record, sampler/shader helpers, and deterministic teardown.
module Ubx.Render.Vk.FullGfxHandles
  ( FullGfxHandles (..)
  , makeSampler
  , loadGBufPairOrStd
  , destroyPipe
  , destroyFullGfxHandles
  )
where

import Control.Monad (when)
import Data.IORef (IORef)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Ubx.Render.Passes.UiOverlay (HudTextLabel)
import Ubx.Render.Shaders (loadOrCookShaderSource)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.UltraShowcase (ShowcaseMeshKind)
import Ubx.Render.Vk.AovPass (AovInspectorPass, destroyAovInspectorPass)
import Ubx.Render.Vk.Arena (GeometryArena, MeshArenaSlice, destroyGeometryArena)
import Ubx.Render.Vk.Bindless (GlobalBindlessTable, destroyGlobalBindlessTable)
import Ubx.Render.Vk.CelestialAssets (CelestialGpuAssets, destroyCelestialGpuAssets)
import Ubx.Render.Vk.ComputeStage (ComputeStage, destroyComputeStage)
import Ubx.Render.Vk.Context (VkContext (..), destroyVkContext)
import Ubx.Render.Vk.FullGfxTypes (GpuImageMipChain)
import Ubx.Render.Vk.GBufferTargets (GBufferPipeline (..), GBufferTargets, destroyGBufferTargets)
import Ubx.Render.Vk.IblProbe (DynamicCubemapIbl, destroyDynamicCubemapIbl)
import Ubx.Render.Vk.IfftOceanPass (IfftOceanResources, destroyIfftOceanResources)
import Ubx.Render.Vk.ParticlesOverlayPass (destroyParticlesOverlayResources)
import Ubx.Render.Vk.ParticlesOverlayTypes (ParticlesOverlayResources)
import Ubx.Render.Vk.PostFxSetup (PostFxResources, destroyImage2DMips, destroyPostFxResources)
import Ubx.Render.Vk.Resources (GpuBuffer, GpuImage, destroyBuffer, destroyImage)
import Ubx.Render.Vk.ShadowAtlasPass (ShadowAtlasResources, destroyShadowAtlasResources)
import Ubx.Render.Vk.TranslucentPipe (ForwardTranslucentPipe, destroyForwardTranslucentPipe)
import Ubx.Render.Vk.UiComponentPipe (StyledUiQuadGpu, UiComponentPipe, destroyUiComponentPipe)
import Ubx.Render.Vk.VolumeImage (GpuImage3D, destroyImage3D)
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

data FullGfxHandles = FullGfxHandles
  { fghCtx :: !VkContext
  , fghOwnsCtx :: !Bool
  , fghIntW :: !Word32
  , fghIntH :: !Word32
  , fghDispW :: !Word32
  , fghDispH :: !Word32
  , fghPool :: !Vk.DescriptorPool
  , fghLinearSampler :: !Vk.Sampler
  , fghNearestSampler :: !Vk.Sampler
  , fghRepeatSampler :: !Vk.Sampler
  , fghArena :: !GeometryArena
  , fghMeshes :: !(Map ShowcaseMeshKind MeshArenaSlice)
  , fghBindless :: !GlobalBindlessTable
  , fghGBuffer :: !GBufferTargets
  , fghGBufStandard :: !GBufferPipeline
  , fghGBufSkinned :: !GBufferPipeline
  , fghGBufTriplanar :: !GBufferPipeline
  , fghGBufLandscape :: !GBufferPipeline
  , fghGBufFoliage :: !GBufferPipeline
  , fghGBufFace :: !GBufferPipeline
  , fghHizPyramid :: !GpuImageMipChain
  , fghMinzStages :: ![ComputeStage]
  , fghCullCamUbo :: !GpuBuffer
  , fghIndirectBuf :: !GpuBuffer
  , fghCountBuf :: !GpuBuffer
  , fghCountReadback :: !GpuBuffer
  , fghCullStage :: !ComputeStage
  , fghShadows :: !ShadowAtlasResources
  , fghOcean :: !IfftOceanResources
  , fghIbl :: !DynamicCubemapIbl
  , fghBrdfLut :: !GpuImage
  , fghBrdfStage :: !ComputeStage
  , fghAtmoTrans :: !GpuImage
  , fghAtmoIrr :: !GpuImage
  , fghAtmoScat :: !GpuImage3D
  , fghAtmoMulti :: !GpuImage
  , fghAtmoTransStage :: !ComputeStage
  , fghAtmoIrrStage :: !ComputeStage
  , fghAtmoScatStage :: !ComputeStage
  , fghAtmoMultiStage :: !ComputeStage
  , fghAtmoCompStage :: !ComputeStage
  , fghSkyUbo :: !GpuBuffer
  , fghDecalCamUbo :: !GpuBuffer
  , fghDecalSsbo :: !GpuBuffer
  , fghGiCamUbo :: !GpuBuffer
  , fghDecalStage :: !ComputeStage
  , fghGtaoImg :: !GpuImage
  , fghSsrImg :: !GpuImage
  , fghSsgiImg :: !GpuImage
  , fghGtaoStage :: !ComputeStage
  , fghSsrStage :: !ComputeStage
  , fghSsgiStage :: !ComputeStage
  , fghClusterCamUbo :: !GpuBuffer
  , fghClusterGridSsbo :: !GpuBuffer
  , fghLightSsbo :: !GpuBuffer
  , fghClusterStage :: !ComputeStage
  , fghLitUbo :: !GpuBuffer
  , fghLitImg :: !GpuImage
  , fghLitStage :: !ComputeStage
  , fghFroxelUbo :: !GpuBuffer
  , fghFogLightSsbo :: !GpuBuffer
  , fghFroxelRaw :: !GpuImage3D
  , fghFroxelHist :: !GpuImage3D
  , fghFroxelInt :: !GpuImage3D
  , fghFroxelInjStage :: !ComputeStage
  , fghFroxelIntStage :: !ComputeStage
  , fghWaterSet1Layout :: !Vk.DescriptorSetLayout
  , fghWaterSet1 :: !Vk.DescriptorSet
  , fghWaterPipe :: !ForwardTranslucentPipe
  , fghStylizedFxPipe :: !ForwardTranslucentPipe
  , fghPostFx :: !PostFxResources
  , fghParticlesOverlay :: !ParticlesOverlayResources
  , fghUiComp :: !UiComponentPipe
  , fghUiPending :: !(IORef ([StyledUiQuadGpu], [HudTextLabel]))
  , fghCelestial :: !CelestialGpuAssets
  , fghAov :: !AovInspectorPass
  , fghQueryPool :: !Vk.QueryPool
  }

makeSampler :: Vk.Device -> Vk.Filter -> Vk.SamplerAddressMode -> IO Vk.Sampler
makeSampler dev flt addr =
  Vk.createSampler
    dev
    ( zero
        { Vk.magFilter = flt
        , Vk.minFilter = flt
        , Vk.mipmapMode =
            if flt == Vk.FILTER_NEAREST then Vk.SAMPLER_MIPMAP_MODE_NEAREST else Vk.SAMPLER_MIPMAP_MODE_LINEAR
        , Vk.addressModeU = addr
        , Vk.addressModeV = addr
        , Vk.addressModeW = addr
        , Vk.maxLod = 12.0
        }
    )
    Nothing

loadGBufPairOrStd ::
  Maybe FilePath -> FilePath -> Text -> FilePath -> ShaderBinaryPair -> IO ShaderBinaryPair
loadGBufPairOrStd mSpirvDir root name relSrc stdFallback = do
  ev <-
    loadOrCookShaderSource
      mSpirvDir
      root
      relSrc
      "vert"
      (Just "vs_main")
      (Just "slang/common")
      (T.unpack name <> ".vert.spv")
  ef <-
    loadOrCookShaderSource
      mSpirvDir
      root
      relSrc
      "frag"
      (Just "fs_main")
      (Just "slang/common")
      (T.unpack name <> ".frag.spv")
  pure $ case (ev, ef) of
    (Right vb, Right fb) -> ShaderBinaryPair name vb fb "vs_main" "fs_main"
    _ -> stdFallback

destroyPipe :: Vk.Device -> GBufferPipeline -> IO ()
destroyPipe dev p = do
  Vk.destroyPipeline dev p.gbpPipeline Nothing
  Vk.destroyPipelineLayout dev p.gbpLayout Nothing

destroyFullGfxHandles :: FullGfxHandles -> IO ()
destroyFullGfxHandles h = do
  let ctx = h.fghCtx
      dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  Vk.destroyQueryPool dev h.fghQueryPool Nothing
  destroyAovInspectorPass h.fghAov
  destroyUiComponentPipe ctx h.fghUiComp
  destroyCelestialGpuAssets ctx h.fghCelestial
  destroyParticlesOverlayResources ctx h.fghParticlesOverlay
  destroyPostFxResources ctx h.fghPostFx
  destroyForwardTranslucentPipe dev h.fghStylizedFxPipe
  destroyForwardTranslucentPipe dev h.fghWaterPipe
  Vk.destroyDescriptorSetLayout dev h.fghWaterSet1Layout Nothing
  mapM_
    (destroyComputeStage dev)
    ( h.fghMinzStages
        <> [ h.fghCullStage
           , h.fghBrdfStage
           , h.fghAtmoTransStage
           , h.fghAtmoIrrStage
           , h.fghAtmoScatStage
           , h.fghAtmoMultiStage
           , h.fghAtmoCompStage
           , h.fghDecalStage
           , h.fghGtaoStage
           , h.fghSsrStage
           , h.fghSsgiStage
           , h.fghClusterStage
           , h.fghLitStage
           , h.fghFroxelInjStage
           , h.fghFroxelIntStage
           ]
    )
  destroyImage3D ctx h.fghFroxelInt
  destroyImage3D ctx h.fghFroxelHist
  destroyImage3D ctx h.fghFroxelRaw
  destroyImage3D ctx h.fghAtmoScat
  mapM_
    (destroyImage ctx)
    [ h.fghLitImg
    , h.fghSsgiImg
    , h.fghSsrImg
    , h.fghGtaoImg
    , h.fghAtmoMulti
    , h.fghAtmoIrr
    , h.fghAtmoTrans
    , h.fghBrdfLut
    ]
  mapM_
    (destroyBuffer ctx)
    [ h.fghFogLightSsbo
    , h.fghFroxelUbo
    , h.fghLitUbo
    , h.fghLightSsbo
    , h.fghClusterGridSsbo
    , h.fghClusterCamUbo
    , h.fghGiCamUbo
    , h.fghDecalSsbo
    , h.fghDecalCamUbo
    , h.fghSkyUbo
    , h.fghCountReadback
    , h.fghCountBuf
    , h.fghIndirectBuf
    , h.fghCullCamUbo
    ]
  destroyDynamicCubemapIbl ctx h.fghIbl
  destroyIfftOceanResources ctx h.fghOcean
  destroyShadowAtlasResources ctx h.fghShadows
  destroyImage2DMips ctx h.fghHizPyramid
  mapM_
    (destroyPipe dev)
    [ h.fghGBufFace
    , h.fghGBufFoliage
    , h.fghGBufLandscape
    , h.fghGBufTriplanar
    , h.fghGBufSkinned
    , h.fghGBufStandard
    ]
  destroyGBufferTargets ctx h.fghGBuffer
  destroyGlobalBindlessTable ctx h.fghBindless
  destroyGeometryArena ctx h.fghArena
  Vk.destroyDescriptorPool dev h.fghPool Nothing
  Vk.destroySampler dev h.fghRepeatSampler Nothing
  Vk.destroySampler dev h.fghNearestSampler Nothing
  Vk.destroySampler dev h.fghLinearSampler Nothing
  when h.fghOwnsCtx $ destroyVkContext ctx
