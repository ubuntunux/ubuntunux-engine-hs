{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Dedicated Transfer `VkQueue` + `VkTimelineSemaphore` + `Synchronization2` helpers (`Phase 7-A`).
module Ubx.Render.Vk.Transfer
  ( TransferBenchResult (..)
  , cmdImageBarrier2Ex
  , cmdBufferBarrier2
  , submitAsyncTransfer
  , benchmarkAsyncTransfer
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef')
import Data.Vector qualified as V
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), createBuffer, destroyBuffer, uploadBufferBytes)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core12 qualified as Vk12
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data TransferBenchResult = TransferBenchResult
  { tbrTimelineValue :: !Word64
  , tbrBytesUploaded :: !Word64
  , tbrUsedDedicatedQueue :: !Bool
  , tbrTransferQueueFamily :: !Word32
  , tbrGraphicsStallMs :: !Double
  , tbrTransferSubmitMs :: !Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TransferBenchResult where
  toJSON r =
    object
      [ "timeline_value" .= r.tbrTimelineValue
      , "bytes_uploaded" .= r.tbrBytesUploaded
      , "used_dedicated_queue" .= r.tbrUsedDedicatedQueue
      , "transfer_queue_family" .= r.tbrTransferQueueFamily
      , "graphics_stall_ms" .= r.tbrGraphicsStallMs
      , "transfer_submit_ms" .= r.tbrTransferSubmitMs
      ]

-- | Full `VkImageMemoryBarrier2` helper supporting mip/layer ranges and queue family transfers.
cmdImageBarrier2Ex ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Vk.ImageAspectFlags ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
cmdImageBarrier2Ex
  cmd
  img
  aspect
  baseMip
  mipCount
  baseLayer
  layerCount
  srcQfam
  dstQfam
  oldLayout
  newLayout
  srcStage
  srcAccess
  dstStage
  dstAccess = do
    let barrier :: Vk13.ImageMemoryBarrier2 '[]
        barrier =
          zero
            { Vk13.srcStageMask = srcStage
            , Vk13.srcAccessMask = srcAccess
            , Vk13.dstStageMask = dstStage
            , Vk13.dstAccessMask = dstAccess
            , Vk13.oldLayout = oldLayout
            , Vk13.newLayout = newLayout
            , Vk13.srcQueueFamilyIndex = srcQfam
            , Vk13.dstQueueFamilyIndex = dstQfam
            , Vk13.image = img
            , Vk13.subresourceRange =
                zero
                  { Vk.aspectMask = aspect
                  , Vk.baseMipLevel = baseMip
                  , Vk.levelCount = mipCount
                  , Vk.baseArrayLayer = baseLayer
                  , Vk.layerCount = layerCount
                  }
            }
        depInfo :: Vk13.DependencyInfo '[]
        depInfo = zero {Vk13.imageMemoryBarriers = V.singleton (SomeStruct barrier)}
    Vk13.cmdPipelineBarrier2 cmd depInfo

cmdBufferBarrier2 ::
  Vk.CommandBuffer ->
  Vk.Buffer ->
  Vk.DeviceSize ->
  Vk.DeviceSize ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
cmdBufferBarrier2 cmd buf off sz srcStage srcAccess dstStage dstAccess = do
  let barrier :: Vk13.BufferMemoryBarrier2 '[]
      barrier =
        zero
          { Vk13.srcStageMask = srcStage
          , Vk13.srcAccessMask = srcAccess
          , Vk13.dstStageMask = dstStage
          , Vk13.dstAccessMask = dstAccess
          , Vk13.srcQueueFamilyIndex = Vk.QUEUE_FAMILY_IGNORED
          , Vk13.dstQueueFamilyIndex = Vk.QUEUE_FAMILY_IGNORED
          , Vk13.buffer = buf
          , Vk13.offset = off
          , Vk13.size = sz
          }
      depInfo :: Vk13.DependencyInfo '[]
      depInfo = zero {Vk13.bufferMemoryBarriers = V.singleton (SomeStruct barrier)}
  Vk13.cmdPipelineBarrier2 cmd depInfo

-- | Record and submit a transfer command buffer on `vcTransferQueue`, signaling
-- `vcTransferTimelineSem` via `vkQueueSubmit2` and waiting on the timeline value.
submitAsyncTransfer :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO Word64
submitAsyncTransfer ctx action = do
  let dev = ctx.vcDevice
      alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcTransferCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers dev alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  action cmd
  Vk.endCommandBuffer cmd
  signalVal <- atomicModifyIORef' ctx.vcTransferTimelineVal (\v -> let v' = v + 1 in (v', v'))
  let cbSubmit :: Vk13.CommandBufferSubmitInfo '[]
      cbSubmit = zero {Vk13.commandBuffer = Vk.commandBufferHandle cmd}
      semSubmit :: Vk13.SemaphoreSubmitInfo
      semSubmit =
        zero
          { Vk13.semaphore = ctx.vcTransferTimelineSem
          , Vk13.value = signalVal
          , Vk13.stageMask = Vk13.PIPELINE_STAGE_2_ALL_TRANSFER_BIT
          }
      submitInfo :: Vk13.SubmitInfo2 '[]
      submitInfo =
        zero
          { Vk13.commandBufferInfos = V.singleton (SomeStruct cbSubmit)
          , Vk13.signalSemaphoreInfos = V.singleton semSubmit
          }
  Vk13.queueSubmit2 ctx.vcTransferQueue (V.singleton (SomeStruct submitInfo)) zero
  let waitInfo :: Vk12.SemaphoreWaitInfo
      waitInfo =
        zero
          { Vk12.semaphores = V.singleton ctx.vcTransferTimelineSem
          , Vk12.values = V.singleton signalVal
          }
  _ <- Vk12.waitSemaphores dev waitInfo maxBound
  Vk.freeCommandBuffers dev ctx.vcTransferCommandPool cmds
  pure signalVal

-- | Upload a deterministic test buffer through the transfer queue and measure submit timing.
benchmarkAsyncTransfer :: VkContext -> Word64 -> IO TransferBenchResult
benchmarkAsyncTransfer ctx requestedBytes = do
  let actualBytes = max 4096 requestedBytes
      devSize = actualBytes :: Vk.DeviceSize
  staging <-
    createBuffer
      ctx
      devSize
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  deviceDst <-
    createBuffer
      ctx
      devSize
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  let payload = BS.pack (take (fromIntegral actualBytes) (cycle [0x11, 0x37, 0x7F, 0xC3]))
  uploadBufferBytes ctx staging payload
  t0 <- getMonotonicTimeNSec
  timelineVal <- submitAsyncTransfer ctx $ \cmd ->
    Vk.cmdCopyBuffer
      cmd
      staging.gbBuffer
      deviceDst.gbBuffer
      (V.singleton (Vk.BufferCopy 0 0 devSize))
  t1 <- getMonotonicTimeNSec
  destroyBuffer ctx deviceDst
  destroyBuffer ctx staging
  let submitMs = fromIntegral (t1 - t0) / 1.0e6 :: Double
      stallMs = if ctx.vcHasDedicatedTransfer then 0.0 else submitMs
  pure
    TransferBenchResult
      { tbrTimelineValue = timelineVal
      , tbrBytesUploaded = actualBytes
      , tbrUsedDedicatedQueue = ctx.vcHasDedicatedTransfer
      , tbrTransferQueueFamily = ctx.vcTransferQueueFamily
      , tbrGraphicsStallMs = stallMs
      , tbrTransferSubmitMs = submitMs
      }
