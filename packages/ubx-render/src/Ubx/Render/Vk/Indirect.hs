{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Reversed-Z `Hi-Z` pyramid + GPU-Driven Indirect Culler (`Phase 7-B`).
module Ubx.Render.Vk.Indirect
  ( HiZIndirectCuller (..)
  , createHiZIndirectCuller
  , recordCullInstances
  , recordDrawIndexedIndirect
  , recordGenerateMinZ
  , readbackVisibleCount
  , destroyHiZIndirectCuller
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Ubx.Core.Math (Vec4)
import Ubx.Render.Vk.Arena (CullPushConstants (..), MinZPushConstants (..), createComputePipe)
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.Transfer (cmdBufferBarrier2, cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core12 qualified as Vk12
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data HiZIndirectCuller = HiZIndirectCuller
  { hizMinzSetLayout :: !Vk.DescriptorSetLayout
  , hizMinzPool :: !Vk.DescriptorPool
  , hizMinzSet :: !Vk.DescriptorSet
  , hizMinzPipeLayout :: !Vk.PipelineLayout
  , hizMinzPipe :: !Vk.Pipeline
  , hizCullSetLayout :: !Vk.DescriptorSetLayout
  , hizCullPool :: !Vk.DescriptorPool
  , hizCullSet :: !Vk.DescriptorSet
  , hizCullPipeLayout :: !Vk.PipelineLayout
  , hizCullPipe :: !Vk.Pipeline
  , hizSampler :: !Vk.Sampler
  , hizPyramid :: !GpuImage
  , hizIndirectBuffer :: !GpuBuffer
  , hizCountBuffer :: !GpuBuffer
  , hizCountReadback :: !GpuBuffer
  , hizMaxInstances :: !Int
  , hizUseIndirectCount :: !Bool
  }

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

createHiZIndirectCuller ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  (ByteString, Text) ->
  (ByteString, Text) ->
  IO HiZIndirectCuller
createHiZIndirectCuller ctx w h rawMaxInst (minzSpv, minzEntry) (cullSpv, cullEntry) = do
  let dev = ctx.vcDevice
      maxInst = max 1 rawMaxInst
      hw = max 1 (w `div` 2)
      hh = max 1 (h `div` 2)
  hizImg <-
    createImage2D
      ctx
      hw
      hh
      Vk.FORMAT_R32_SFLOAT
      ( Vk.IMAGE_USAGE_STORAGE_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      )
      Vk.IMAGE_ASPECT_COLOR_BIT
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_NEAREST
          , Vk.minFilter = Vk.FILTER_NEAREST
          , Vk.mipmapMode = Vk.SAMPLER_MIPMAP_MODE_NEAREST
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          }
      )
      Nothing
  let mkB bIdx bTy =
        zero
          { Vk.binding = bIdx
          , Vk.descriptorType = bTy
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
  minzDsl <-
    Vk.createDescriptorSetLayout
      dev
      ( zero
          { Vk.bindings =
              V.fromList [mkB 0 Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, mkB 1 Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE]
          }
      )
      Nothing
  minzPool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 1
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 1
                ]
          }
      )
      Nothing
  minzSet <-
    V.head
      <$> Vk.allocateDescriptorSets
        dev
        (zero {Vk.descriptorPool = minzPool, Vk.setLayouts = V.singleton minzDsl})
  (minzPl, minzPipe) <- createComputePipe dev minzDsl 16 minzSpv minzEntry

  cullDsl <-
    Vk.createDescriptorSetLayout
      dev
      ( zero
          { Vk.bindings =
              V.fromList
                [ mkB 0 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                , mkB 1 Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                , mkB 2 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                , mkB 3 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                ]
          }
      )
      Nothing
  cullPool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 3
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 1
                ]
          }
      )
      Nothing
  cullSet <-
    V.head
      <$> Vk.allocateDescriptorSets
        dev
        (zero {Vk.descriptorPool = cullPool, Vk.setLayouts = V.singleton cullDsl})
  (cullPl, cullPipe) <- createComputePipe dev cullDsl 112 cullSpv cullEntry

  indBuf <-
    createBuffer
      ctx
      (fromIntegral (maxInst * 20))
      ( Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_INDIRECT_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      )
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  cntBuf <-
    createBuffer
      ctx
      4
      ( Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_INDIRECT_BUFFER_BIT
          .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT
          .|. Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      )
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  cntRb <-
    createBuffer
      ctx
      4
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  pure
    HiZIndirectCuller
      { hizMinzSetLayout = minzDsl
      , hizMinzPool = minzPool
      , hizMinzSet = minzSet
      , hizMinzPipeLayout = minzPl
      , hizMinzPipe = minzPipe
      , hizCullSetLayout = cullDsl
      , hizCullPool = cullPool
      , hizCullSet = cullSet
      , hizCullPipeLayout = cullPl
      , hizCullPipe = cullPipe
      , hizSampler = sampler
      , hizPyramid = hizImg
      , hizIndirectBuffer = indBuf
      , hizCountBuffer = cntBuf
      , hizCountReadback = cntRb
      , hizMaxInstances = maxInst
      , hizUseIndirectCount = ctx.vcDrawIndirectCountSupported
      }

recordCullInstances ::
  Vk.Device ->
  HiZIndirectCuller ->
  Vk.CommandBuffer ->
  Vk.Buffer ->
  Word32 ->
  (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4) ->
  Float ->
  Bool ->
  IO ()
recordCullInstances dev c cmd instanceSsbo instCount planes nearPlane useHiz = do
  cmdImageBarrier2Ex
    cmd
    c.hizPyramid.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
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
  Vk.cmdFillBuffer cmd c.hizCountBuffer.gbBuffer 0 4 0
  cmdBufferBarrier2
    cmd
    c.hizCountBuffer.gbBuffer
    0
    4
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    (Vk13.ACCESS_2_SHADER_READ_BIT .|. Vk13.ACCESS_2_SHADER_WRITE_BIT)
  let wBuf bIdx buf sz =
        zero
          { Vk.dstSet = c.hizCullSet
          , Vk.dstBinding = bIdx
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo buf 0 sz)
          }
      wImg :: Vk.WriteDescriptorSet '[]
      wImg =
        zero
          { Vk.dstSet = c.hizCullSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton
                (Vk.DescriptorImageInfo c.hizSampler c.hizPyramid.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
      writes =
        V.fromList
          [ SomeStruct (wBuf 0 instanceSsbo Vk.WHOLE_SIZE)
          , SomeStruct wImg
          , SomeStruct (wBuf 2 c.hizIndirectBuffer.gbBuffer c.hizIndirectBuffer.gbSize)
          , SomeStruct (wBuf 3 c.hizCountBuffer.gbBuffer 4)
          ]
  Vk.updateDescriptorSets dev writes V.empty
  let hw = if useHiz then c.hizPyramid.giWidth else 0
      hh = if useHiz then c.hizPyramid.giHeight else 0
      pc = CullPushConstants instCount hw hh nearPlane planes
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE c.hizCullPipe
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    c.hizCullPipeLayout
    0
    (V.singleton c.hizCullSet)
    V.empty
  with pc $ \p ->
    Vk.cmdPushConstants cmd c.hizCullPipeLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 112 (castPtr p)
  Vk.cmdDispatch cmd (divCeil (max 1 instCount) 64) 1 1
  cmdBufferBarrier2
    cmd
    c.hizIndirectBuffer.gbBuffer
    0
    c.hizIndirectBuffer.gbSize
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_DRAW_INDIRECT_BIT
    Vk13.ACCESS_2_INDIRECT_COMMAND_READ_BIT
  cmdBufferBarrier2
    cmd
    c.hizCountBuffer.gbBuffer
    0
    4
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    (Vk13.PIPELINE_STAGE_2_DRAW_INDIRECT_BIT .|. Vk13.PIPELINE_STAGE_2_TRANSFER_BIT)
    (Vk13.ACCESS_2_INDIRECT_COMMAND_READ_BIT .|. Vk13.ACCESS_2_TRANSFER_READ_BIT)
  Vk.cmdCopyBuffer
    cmd
    c.hizCountBuffer.gbBuffer
    c.hizCountReadback.gbBuffer
    (V.singleton (Vk.BufferCopy 0 0 4))

recordDrawIndexedIndirect :: HiZIndirectCuller -> Vk.CommandBuffer -> Word32 -> IO ()
recordDrawIndexedIndirect c cmd maxDrawCount =
  if c.hizUseIndirectCount
    then
      Vk12.cmdDrawIndexedIndirectCount
        cmd
        c.hizIndirectBuffer.gbBuffer
        0
        c.hizCountBuffer.gbBuffer
        0
        maxDrawCount
        20
    else
      Vk.cmdDrawIndexedIndirect cmd c.hizIndirectBuffer.gbBuffer 0 maxDrawCount 20

recordGenerateMinZ :: Vk.Device -> HiZIndirectCuller -> Vk.CommandBuffer -> GpuImage -> IO ()
recordGenerateMinZ dev c cmd depthImg = do
  cmdImageBarrier2Ex
    cmd
    depthImg.giImage
    Vk.IMAGE_ASPECT_DEPTH_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
  cmdImageBarrier2Ex
    cmd
    c.hizPyramid.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  let wSrc :: Vk.WriteDescriptorSet '[]
      wSrc =
        zero
          { Vk.dstSet = c.hizMinzSet
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton
                (Vk.DescriptorImageInfo c.hizSampler depthImg.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
      wDst :: Vk.WriteDescriptorSet '[]
      wDst =
        zero
          { Vk.dstSet = c.hizMinzSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo zero c.hizPyramid.giView Vk.IMAGE_LAYOUT_GENERAL)
          }
  Vk.updateDescriptorSets dev (V.fromList [SomeStruct wSrc, SomeStruct wDst]) V.empty
  let pc = MinZPushConstants depthImg.giWidth depthImg.giHeight c.hizPyramid.giWidth c.hizPyramid.giHeight
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE c.hizMinzPipe
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    c.hizMinzPipeLayout
    0
    (V.singleton c.hizMinzSet)
    V.empty
  with pc $ \p ->
    Vk.cmdPushConstants cmd c.hizMinzPipeLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 16 (castPtr p)
  Vk.cmdDispatch cmd (divCeil c.hizPyramid.giWidth 8) (divCeil c.hizPyramid.giHeight 8) 1
  cmdImageBarrier2Ex
    cmd
    c.hizPyramid.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT

readbackVisibleCount :: VkContext -> HiZIndirectCuller -> IO Word32
readbackVisibleCount ctx c = do
  ptr <- Vk.mapMemory ctx.vcDevice c.hizCountReadback.gbMemory 0 4 zero
  val <- peek (castPtr ptr :: Ptr Word32)
  Vk.unmapMemory ctx.vcDevice c.hizCountReadback.gbMemory
  pure val

destroyHiZIndirectCuller :: VkContext -> HiZIndirectCuller -> IO ()
destroyHiZIndirectCuller ctx c = do
  let dev = ctx.vcDevice
  destroyBuffer ctx c.hizCountReadback
  destroyBuffer ctx c.hizCountBuffer
  destroyBuffer ctx c.hizIndirectBuffer
  destroyImage ctx c.hizPyramid
  Vk.destroySampler dev c.hizSampler Nothing
  Vk.destroyPipeline dev c.hizCullPipe Nothing
  Vk.destroyPipelineLayout dev c.hizCullPipeLayout Nothing
  Vk.destroyDescriptorPool dev c.hizCullPool Nothing
  Vk.destroyDescriptorSetLayout dev c.hizCullSetLayout Nothing
  Vk.destroyPipeline dev c.hizMinzPipe Nothing
  Vk.destroyPipelineLayout dev c.hizMinzPipeLayout Nothing
  Vk.destroyDescriptorPool dev c.hizMinzPool Nothing
  Vk.destroyDescriptorSetLayout dev c.hizMinzSetLayout Nothing
