{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Dynamic Cubemap IBL probe (`blend` -> `convolve` -> `prefilter`) (`Phase 7-C`).
module Ubx.Render.Vk.IblProbe
  ( DynamicCubemapIbl (..)
  , createDynamicCubemapIbl
  , recordUpdateIbl
  , destroyDynamicCubemapIbl
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (castPtr)
import GHC.Float (castFloatToWord32)
import Ubx.Render.Vk.Arena (createComputePipe)
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.CubeImage
  ( CubeImage (..)
  , createCubeImage
  , destroyCubeImage
  , uploadProceduralSkyCube
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data IblPipe = IblPipe
  { ipSetLayout :: !Vk.DescriptorSetLayout
  , ipDescSet :: !Vk.DescriptorSet
  , ipPipeLayout :: !Vk.PipelineLayout
  , ipPipeline :: !Vk.Pipeline
  }

data DynamicCubemapIbl = DynamicCubemapIbl
  { iblSkyA :: !CubeImage
  , iblSkyB :: !CubeImage
  , iblEnvBlended :: !CubeImage
  , iblIrradiance :: !CubeImage
  , iblPrefilter :: !CubeImage
  , iblSampler :: !Vk.Sampler
  , iblPool :: !Vk.DescriptorPool
  , iblBlendPipe :: !IblPipe
  , iblConvolvePipe :: !IblPipe
  , iblPrefilterPipe :: !IblPipe
  }

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

buildIblPipe ::
  Vk.Device -> Vk.DescriptorPool -> [(Word32, Vk.DescriptorType)] -> ByteString -> IO IblPipe
buildIblPipe dev pool binds spv = do
  let bs =
        V.fromList
          [ zero
              { Vk.binding = bIdx
              , Vk.descriptorType = bTy
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
              }
          | (bIdx, bTy) <- binds
          ]
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = bs}) Nothing
  dset <-
    V.head
      <$> Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  (pl, pipe) <- createComputePipe dev dsl 16 spv "main"
  pure (IblPipe dsl dset pl pipe)

writeCubeDesc ::
  Vk.Device -> Vk.DescriptorSet -> Vk.Sampler -> [Vk.ImageView] -> Vk.ImageView -> IO ()
writeCubeDesc dev dset sampler srcViews dstView = do
  let sampledWrites =
        [ SomeStruct
            ( zero
                { Vk.dstSet = dset
                , Vk.dstBinding = bIdx
                , Vk.descriptorCount = 1
                , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                , Vk.imageInfo =
                    V.singleton (Vk.DescriptorImageInfo sampler v Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
                } ::
                Vk.WriteDescriptorSet '[]
            )
        | (bIdx, v) <- zip [0 :: Word32 ..] srcViews
        ]
      dstWrite =
        SomeStruct
          ( zero
              { Vk.dstSet = dset
              , Vk.dstBinding = fromIntegral (length srcViews)
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
              , Vk.imageInfo =
                  V.singleton (Vk.DescriptorImageInfo zero dstView Vk.IMAGE_LAYOUT_GENERAL)
              } ::
              Vk.WriteDescriptorSet '[]
          )
  Vk.updateDescriptorSets dev (V.fromList (sampledWrites <> [dstWrite])) V.empty

createDynamicCubemapIbl ::
  VkContext ->
  Word32 ->
  Word32 ->
  Word32 ->
  ByteString ->
  ByteString ->
  ByteString ->
  IO DynamicCubemapIbl
createDynamicCubemapIbl ctx envSz irrSz prefSz blendSpv convSpv prefSpv = do
  let dev = ctx.vcDevice
      skyU = Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      rwU = Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_STORAGE_BIT
  skyA <- createCubeImage ctx envSz skyU
  skyB <- createCubeImage ctx envSz skyU
  uploadProceduralSkyCube ctx skyA False
  uploadProceduralSkyCube ctx skyB True
  envB <- createCubeImage ctx envSz rwU
  irr <- createCubeImage ctx irrSz rwU
  pref <- createCubeImage ctx prefSz rwU
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_LINEAR
          , Vk.minFilter = Vk.FILTER_LINEAR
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
          { Vk.maxSets = 3
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 4
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 3
                ]
          }
      )
      Nothing
  blendP <-
    buildIblPipe
      dev
      pool
      [ (0, Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
      , (1, Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
      , (2, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE)
      ]
      blendSpv
  convP <-
    buildIblPipe
      dev
      pool
      [ (0, Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
      , (1, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE)
      ]
      convSpv
  prefP <-
    buildIblPipe
      dev
      pool
      [ (0, Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
      , (1, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE)
      ]
      prefSpv
  writeCubeDesc dev blendP.ipDescSet sampler [skyA.ciCubeView, skyB.ciCubeView] envB.ciArrayView
  writeCubeDesc dev convP.ipDescSet sampler [envB.ciCubeView] irr.ciArrayView
  writeCubeDesc dev prefP.ipDescSet sampler [envB.ciCubeView] pref.ciArrayView
  pure (DynamicCubemapIbl skyA skyB envB irr pref sampler pool blendP convP prefP)

cubeBarrier ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.AccessFlags2 ->
  IO ()
cubeBarrier cmd img oldL newL =
  cmdImageBarrier2Ex
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    6
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    oldL
    newL
    Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
    (Vk13.ACCESS_2_SHADER_WRITE_BIT .|. Vk13.ACCESS_2_SHADER_READ_BIT)
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT

dispatchIbl :: Vk.CommandBuffer -> IblPipe -> [Word32] -> Word32 -> IO ()
dispatchIbl cmd p pcWords sz = do
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE p.ipPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    p.ipPipeLayout
    0
    (V.singleton p.ipDescSet)
    V.empty
  withArray pcWords $ \ptr ->
    Vk.cmdPushConstants cmd p.ipPipeLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 16 (castPtr ptr)
  Vk.cmdDispatch cmd (divCeil sz 8) (divCeil sz 8) 6

recordUpdateIbl :: DynamicCubemapIbl -> Vk.CommandBuffer -> Float -> Float -> IO ()
recordUpdateIbl ibl cmd blendRatio prefRough = do
  cubeBarrier
    cmd
    ibl.iblEnvBlended.ciImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  let rClamped = max 0.0 (min 1.0 blendRatio)
  dispatchIbl cmd ibl.iblBlendPipe [castFloatToWord32 rClamped, 0, 0, 0] ibl.iblEnvBlended.ciSize
  cubeBarrier
    cmd
    ibl.iblEnvBlended.ciImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.ACCESS_2_SHADER_READ_BIT
  cubeBarrier
    cmd
    ibl.iblIrradiance.ciImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  cubeBarrier
    cmd
    ibl.iblPrefilter.ciImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  dispatchIbl cmd ibl.iblConvolvePipe [castFloatToWord32 1.0, 16, 8, 0] ibl.iblIrradiance.ciSize
  let roughC = max 0.04 (min 1.0 prefRough)
  dispatchIbl cmd ibl.iblPrefilterPipe [castFloatToWord32 roughC, 24, 0, 0] ibl.iblPrefilter.ciSize
  cubeBarrier
    cmd
    ibl.iblIrradiance.ciImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.ACCESS_2_SHADER_READ_BIT
  cubeBarrier
    cmd
    ibl.iblPrefilter.ciImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.ACCESS_2_SHADER_READ_BIT

destroyDynamicCubemapIbl :: VkContext -> DynamicCubemapIbl -> IO ()
destroyDynamicCubemapIbl ctx ibl = do
  let dev = ctx.vcDevice
      destroyP p = do
        Vk.destroyPipeline dev p.ipPipeline Nothing
        Vk.destroyPipelineLayout dev p.ipPipeLayout Nothing
        Vk.destroyDescriptorSetLayout dev p.ipSetLayout Nothing
  mapM_ destroyP [ibl.iblBlendPipe, ibl.iblConvolvePipe, ibl.iblPrefilterPipe]
  Vk.destroyDescriptorPool dev ibl.iblPool Nothing
  Vk.destroySampler dev ibl.iblSampler Nothing
  mapM_
    (destroyCubeImage ctx)
    [ibl.iblPrefilter, ibl.iblIrradiance, ibl.iblEnvBlended, ibl.iblSkyB, ibl.iblSkyA]
