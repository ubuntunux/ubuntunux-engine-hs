{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Reusable Vulkan compute stage helper (`Phase 7-C+`, reused in `7-D`/`7-E`/`9-B`/`10-B`).
module Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , writeCsUbo
  , writeCsSsbo
  , writeCsSampled
  , writeCsSampledWithLayout
  , writeCsStorageImg
  , dispatchComputeWords
  , dispatchComputeGroups
  , dispatchComputeBytes
  , destroyComputeStage
  )
where

import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (castPtr)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

data ComputeStage = ComputeStage
  { csSetLayout :: !Vk.DescriptorSetLayout
  , csDescSet :: !Vk.DescriptorSet
  , csPipeLayout :: !Vk.PipelineLayout
  , csPipeline :: !Vk.Pipeline
  , csPushBytes :: !Word32
  }

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

createComputeStage ::
  Vk.Device ->
  Vk.DescriptorPool ->
  [(Word32, Vk.DescriptorType)] ->
  Word32 ->
  ByteString ->
  Text ->
  IO ComputeStage
createComputeStage dev pool bindings pushBytes spv entry = do
  let bs =
        V.fromList
          [ zero
              { Vk.binding = bIdx
              , Vk.descriptorType = bTy
              , Vk.descriptorCount = 1
              , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
              }
          | (bIdx, bTy) <- bindings
          ]
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = bs}) Nothing
  dset <-
    V.head
      <$> Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let ranges =
        if pushBytes > 0
          then V.singleton (Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 pushBytes)
          else V.empty
  pl <-
    Vk.createPipelineLayout
      dev
      (zero {Vk.setLayouts = V.singleton dsl, Vk.pushConstantRanges = ranges})
      Nothing
  shMod <- Vk.createShaderModule dev (zero {Vk.code = spv}) Nothing
  let stageInfo :: Vk.PipelineShaderStageCreateInfo '[]
      stageInfo =
        zero
          { Vk.stage = Vk.SHADER_STAGE_COMPUTE_BIT
          , Vk.module' = shMod
          , Vk.name = TE.encodeUtf8 entry
          }
      cpInfo :: Vk.ComputePipelineCreateInfo '[]
      cpInfo = zero {Vk.stage = SomeStruct stageInfo, Vk.layout = pl}
  (_, pipes) <- Vk.createComputePipelines dev zero (V.singleton (SomeStruct cpInfo)) Nothing
  Vk.destroyShaderModule dev shMod Nothing
  pure (ComputeStage dsl dset pl (V.head pipes) pushBytes)

writeCsUbo :: Vk.Device -> Vk.DescriptorSet -> Word32 -> Vk.Buffer -> IO ()
writeCsUbo dev dset binding buf = do
  let w :: Vk.WriteDescriptorSet '[]
      w =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = binding
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo buf 0 Vk.WHOLE_SIZE)
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct w)) V.empty

writeCsSsbo :: Vk.Device -> Vk.DescriptorSet -> Word32 -> Vk.Buffer -> IO ()
writeCsSsbo dev dset binding buf = do
  let w :: Vk.WriteDescriptorSet '[]
      w =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = binding
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo buf 0 Vk.WHOLE_SIZE)
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct w)) V.empty

writeCsSampled :: Vk.Device -> Vk.DescriptorSet -> Word32 -> Vk.Sampler -> Vk.ImageView -> IO ()
writeCsSampled dev dset binding sampler view =
  writeCsSampledWithLayout dev dset binding sampler view Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL

writeCsSampledWithLayout ::
  Vk.Device -> Vk.DescriptorSet -> Word32 -> Vk.Sampler -> Vk.ImageView -> Vk.ImageLayout -> IO ()
writeCsSampledWithLayout dev dset binding sampler view layout = do
  let w :: Vk.WriteDescriptorSet '[]
      w =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = binding
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo sampler view layout)
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct w)) V.empty

writeCsStorageImg :: Vk.Device -> Vk.DescriptorSet -> Word32 -> Vk.ImageView -> IO ()
writeCsStorageImg dev dset binding view = do
  let w :: Vk.WriteDescriptorSet '[]
      w =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = binding
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo zero view Vk.IMAGE_LAYOUT_GENERAL)
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct w)) V.empty

dispatchComputeWords :: Vk.CommandBuffer -> ComputeStage -> [Word32] -> Word32 -> Word32 -> IO ()
dispatchComputeWords cmd st wordsPc w h =
  dispatchComputeGroups cmd st wordsPc (divCeil (max 1 w) 8) (divCeil (max 1 h) 8) 1

dispatchComputeGroups ::
  Vk.CommandBuffer -> ComputeStage -> [Word32] -> Word32 -> Word32 -> Word32 -> IO ()
dispatchComputeGroups cmd st wordsPc gx gy gz = do
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE st.csPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    st.csPipeLayout
    0
    (V.singleton st.csDescSet)
    V.empty
  when (st.csPushBytes > 0 && not (null wordsPc)) $
    withArray wordsPc $ \ptr ->
      Vk.cmdPushConstants cmd st.csPipeLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 st.csPushBytes (castPtr ptr)
  Vk.cmdDispatch cmd gx gy gz

dispatchComputeBytes :: Vk.CommandBuffer -> ComputeStage -> ByteString -> Word32 -> Word32 -> IO ()
dispatchComputeBytes cmd st pcBytes w h = do
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE st.csPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    st.csPipeLayout
    0
    (V.singleton st.csDescSet)
    V.empty
  when (st.csPushBytes > 0) $
    unsafeUseAsCStringLen pcBytes $ \(ptr, len) ->
      Vk.cmdPushConstants
        cmd
        st.csPipeLayout
        Vk.SHADER_STAGE_COMPUTE_BIT
        0
        (fromIntegral len)
        (castPtr ptr)
  Vk.cmdDispatch cmd (divCeil (max 1 w) 8) (divCeil (max 1 h) 8) 1

destroyComputeStage :: Vk.Device -> ComputeStage -> IO ()
destroyComputeStage dev st = do
  Vk.destroyPipeline dev st.csPipeline Nothing
  Vk.destroyPipelineLayout dev st.csPipeLayout Nothing
  Vk.destroyDescriptorSetLayout dev st.csSetLayout Nothing
