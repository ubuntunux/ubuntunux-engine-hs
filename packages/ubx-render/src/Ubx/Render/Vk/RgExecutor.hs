{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Executable Dual-Resolution `RenderGraph` runtime (`Phase 7-A`).
-- Combines real `VK_IMAGE_CREATE_ALIAS_BIT` transient VRAM aliasing, internal-res scene rendering,
-- upsample to display resolution, and optional `1.0x` Live AOV Inspector dispatch.
module Ubx.Render.Vk.RgExecutor
  ( RgFrameStats (..)
  , DualResRgExecutor (..)
  , createDualResRgExecutor
  , registerDemoRgAovTargets
  , resizeDualResRgExecutor
  , renderDualResFrameToTarget
  , renderDualResFrameToRgba
  , destroyDualResRgExecutor
  )
where

import Control.Monad (when)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Foreign.Storable (sizeOf)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Ubx.Core.Schema (RenderFramePacket (..))
import Ubx.Render.MeshAssets (LoadedMeshData (..))
import Ubx.Render.Passes.AovInspector (AovInspectConfig (..))
import Ubx.Render.RenderGraph (DualResolutionConfig (..), mkDualResolutionConfig)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.Allocator
  ( AliasedImage (..)
  , AliasedImageSpec (..)
  , AliasedTransientPool (..)
  , allocateAliasedImages
  , freeAliasedPool
  , lookupAliasedImage
  )
import Ubx.Render.Vk.AovPass
  ( AovInspectorPass
  , createAovInspectorPass
  , destroyAovInspectorPass
  , recordAovInspector
  , registerDemoAovTargets
  , resizeAovOutput
  )
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2)
import Ubx.Render.Vk.Offscreen (recordScenePass, uploadCameraUniform)
import Ubx.Render.Vk.Pipeline
  ( StaticPbrPipeline (..)
  , createStaticPbrPipeline
  , destroyStaticPbrPipeline
  )
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  , uploadBufferBytes
  )
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data RgFrameStats = RgFrameStats
  { rfsInternalWidth :: !Word32
  , rfsInternalHeight :: !Word32
  , rfsDisplayWidth :: !Word32
  , rfsDisplayHeight :: !Word32
  , rfsRenderScale :: !Float
  , rfsMipLodBias :: !Float
  , rfsActivePasses :: !Word32
  , rfsTransientUnaliasedBytes :: !Word64
  , rfsTransientAliasedBytes :: !Word64
  , rfsTransientSavedBytes :: !Word64
  , rfsTransientBlockCount :: !Int
  , rfsFrameGpuMs :: !Double
  , rfsAovEnabled :: !Bool
  , rfsAovTarget :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RgFrameStats where
  toJSON s =
    object
      [ "internal_width" .= s.rfsInternalWidth
      , "internal_height" .= s.rfsInternalHeight
      , "display_width" .= s.rfsDisplayWidth
      , "display_height" .= s.rfsDisplayHeight
      , "render_scale" .= s.rfsRenderScale
      , "mip_lod_bias" .= s.rfsMipLodBias
      , "active_passes" .= s.rfsActivePasses
      , "transient_unaliased_bytes" .= s.rfsTransientUnaliasedBytes
      , "transient_aliased_bytes" .= s.rfsTransientAliasedBytes
      , "transient_saved_bytes" .= s.rfsTransientSavedBytes
      , "transient_block_count" .= s.rfsTransientBlockCount
      , "frame_gpu_ms" .= s.rfsFrameGpuMs
      , "aov_enabled" .= s.rfsAovEnabled
      , "aov_target" .= s.rfsAovTarget
      ]

data DualResRgExecutor = DualResRgExecutor
  { dreCtx :: !VkContext
  , drePipeline :: !StaticPbrPipeline
  , dreCameraUbo :: !GpuBuffer
  , dreWhiteTex :: !GpuImage
  , dreVertexBuf :: !GpuBuffer
  , dreIndexBuf :: !GpuBuffer
  , dreIndexCount :: !Word32
  , dreAovPass :: !AovInspectorPass
  , dreDualRes :: !(IORef DualResolutionConfig)
  , dreTransientPool :: !(IORef AliasedTransientPool)
  , dreInternalDepth :: !(IORef GpuImage)
  , dreDisplayOutput :: !(IORef GpuImage)
  , dreReadback :: !(IORef GpuBuffer)
  , dreCmdBuf :: !Vk.CommandBuffer
  , dreFence :: !Vk.Fence
  }

transientSpecs :: Word32 -> Word32 -> [AliasedImageSpec]
transientSpecs iw ih =
  let usage =
        Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
   in [ AliasedImageSpec
          "transient_zprepass_scratch"
          iw
          ih
          Vk.FORMAT_R8G8B8A8_UNORM
          usage
          Vk.IMAGE_ASPECT_COLOR_BIT
          0
          0
      , AliasedImageSpec "internal_color" iw ih Vk.FORMAT_R8G8B8A8_UNORM usage Vk.IMAGE_ASPECT_COLOR_BIT 1 2
      , AliasedImageSpec
          "transient_postfx_scratch"
          iw
          ih
          Vk.FORMAT_R8G8B8A8_UNORM
          usage
          Vk.IMAGE_ASPECT_COLOR_BIT
          3
          3
      ]

createStorableBuf :: VS.Storable a => VkContext -> [a] -> Vk.BufferUsageFlags -> IO GpuBuffer
createStorableBuf ctx xs usage = do
  let vec = VS.fromList xs
      sz = case xs of
        (x : _) -> fromIntegral (VS.length vec * sizeOf x)
        [] -> 0
  buf <-
    createBuffer
      ctx
      (max 16 sz)
      usage
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 buf.gbSize zero
  pokeArray (castPtr ptr) xs
  Vk.unmapMemory ctx.vcDevice buf.gbMemory
  pure buf

createWhiteTex1x1 :: VkContext -> IO GpuImage
createWhiteTex1x1 ctx = do
  img <-
    createImage2D
      ctx
      1
      1
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  staging <-
    createBuffer
      ctx
      4
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  uploadBufferBytes ctx staging (BS.pack [255, 255, 255, 255])
  let alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers ctx.vcDevice alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  cmdImageBarrier2
    cmd
    img.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
  let reg =
        Vk.BufferImageCopy
          0
          0
          0
          (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
          (Vk.Offset3D 0 0 0)
          (Vk.Extent3D 1 1 1)
  Vk.cmdCopyBufferToImage
    cmd
    staging.gbBuffer
    img.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    (V.singleton reg)
  cmdImageBarrier2
    cmd
    img.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
  Vk.endCommandBuffer cmd
  fence <- Vk.createFence ctx.vcDevice zero Nothing
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) fence
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton fence) True maxBound
  Vk.destroyFence ctx.vcDevice fence Nothing
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds
  destroyBuffer ctx staging
  pure img

allocateTargets ::
  VkContext ->
  DualResolutionConfig ->
  IO (AliasedTransientPool, GpuImage, GpuImage, GpuBuffer)
allocateTargets ctx dr = do
  pool <- allocateAliasedImages ctx (transientSpecs dr.drcInternalWidth dr.drcInternalHeight)
  depthImg <-
    createImage2D
      ctx
      dr.drcInternalWidth
      dr.drcInternalHeight
      Vk.FORMAT_D32_SFLOAT
      Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
      Vk.IMAGE_ASPECT_DEPTH_BIT
  dispImg <-
    createImage2D
      ctx
      dr.drcDisplayWidth
      dr.drcDisplayHeight
      Vk.FORMAT_R8G8B8A8_UNORM
      ( Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
      )
      Vk.IMAGE_ASPECT_COLOR_BIT
  let rbSize = fromIntegral dr.drcDisplayWidth * fromIntegral dr.drcDisplayHeight * 4
  rbBuf <-
    createBuffer
      ctx
      (max 4 rbSize)
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  pure (pool, depthImg, dispImg, rbBuf)

createDualResRgExecutor ::
  VkContext ->
  ShaderBinaryPair ->
  ByteString ->
  LoadedMeshData ->
  Word32 ->
  Word32 ->
  Float ->
  IO DualResRgExecutor
createDualResRgExecutor ctx pbrShaders aovCompSpv mesh dispW dispH renderScale = do
  let dr = mkDualResolutionConfig dispW dispH renderScale
  camUbo <-
    createBuffer
      ctx
      160
      Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  whiteTex <- createWhiteTex1x1 ctx
  vBuf <- createStorableBuf ctx mesh.lmdVertices Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
  iBuf <- createStorableBuf ctx mesh.lmdIndices Vk.BUFFER_USAGE_INDEX_BUFFER_BIT
  pipe <- createStaticPbrPipeline ctx pbrShaders Vk.FORMAT_R8G8B8A8_UNORM Vk.FORMAT_D32_SFLOAT
  let bInfo = Vk.DescriptorBufferInfo camUbo.gbBuffer 0 160
      iInfo = Vk.DescriptorImageInfo pipe.sppSampler whiteTex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      w0 :: Vk.WriteDescriptorSet '[]
      w0 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.bufferInfo = V.singleton bInfo
          }
      w1 :: Vk.WriteDescriptorSet '[]
      w1 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo = V.singleton iInfo
          }
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [SomeStruct w0, SomeStruct w1]) V.empty
  aovPass <- createAovInspectorPass ctx aovCompSpv dr.drcDisplayWidth dr.drcDisplayHeight
  (pool, depthImg, dispImg, rbBuf) <- allocateTargets ctx dr
  drRef <- newIORef dr
  poolRef <- newIORef pool
  depthRef <- newIORef depthImg
  dispRef <- newIORef dispImg
  rbRef <- newIORef rbBuf
  cmds <-
    Vk.allocateCommandBuffers
      ctx.vcDevice
      ( zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
      )
  fence <- Vk.createFence ctx.vcDevice zero Nothing
  pure
    DualResRgExecutor
      { dreCtx = ctx
      , drePipeline = pipe
      , dreCameraUbo = camUbo
      , dreWhiteTex = whiteTex
      , dreVertexBuf = vBuf
      , dreIndexBuf = iBuf
      , dreIndexCount = fromIntegral (length mesh.lmdIndices)
      , dreAovPass = aovPass
      , dreDualRes = drRef
      , dreTransientPool = poolRef
      , dreInternalDepth = depthRef
      , dreDisplayOutput = dispRef
      , dreReadback = rbRef
      , dreCmdBuf = V.head cmds
      , dreFence = fence
      }

registerDemoRgAovTargets :: DualResRgExecutor -> IO ()
registerDemoRgAovTargets ex = registerDemoAovTargets ex.dreAovPass

resizeDualResRgExecutor :: DualResRgExecutor -> Word32 -> Word32 -> Float -> IO ()
resizeDualResRgExecutor ex dispW dispH renderScale = do
  let dr = mkDualResolutionConfig dispW dispH renderScale
  Vk.deviceWaitIdle ex.dreCtx.vcDevice
  readIORef ex.dreTransientPool >>= freeAliasedPool ex.dreCtx
  readIORef ex.dreInternalDepth >>= destroyImage ex.dreCtx
  readIORef ex.dreDisplayOutput >>= destroyImage ex.dreCtx
  readIORef ex.dreReadback >>= destroyBuffer ex.dreCtx
  (pool, depthImg, dispImg, rbBuf) <- allocateTargets ex.dreCtx dr
  writeIORef ex.dreDualRes dr
  writeIORef ex.dreTransientPool pool
  writeIORef ex.dreInternalDepth depthImg
  writeIORef ex.dreDisplayOutput dispImg
  writeIORef ex.dreReadback rbBuf
  resizeAovOutput ex.dreAovPass dr.drcDisplayWidth dr.drcDisplayHeight

-- | Record Dual-Res RenderGraph onto an arbitrary display `Vk.Image` (e.g., offscreen or swapchain).
-- Leaves `targetImg` in `TRANSFER_DST_OPTIMAL`.
renderDualResFrameToTarget ::
  DualResRgExecutor ->
  Vk.CommandBuffer ->
  Vk.Image ->
  Word32 ->
  Word32 ->
  RenderFramePacket ->
  AovInspectConfig ->
  IO RgFrameStats
renderDualResFrameToTarget ex cmd targetImg dstW dstH packet aovCfg = do
  dr <- readIORef ex.dreDualRes
  pool <- readIORef ex.dreTransientPool
  depthImg <- readIORef ex.dreInternalDepth
  let internalImg = case lookupAliasedImage "internal_color" pool of
        Just ai -> ai
        Nothing -> error "internal_color missing from AliasedTransientPool"
      iw = dr.drcInternalWidth
      ih = dr.drcInternalHeight
  uploadCameraUniform ex.dreCtx ex.dreCameraUbo packet.rfpCamera iw ih
  cmdImageBarrier2
    cmd
    internalImg.aiImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
  cmdImageBarrier2
    cmd
    depthImg.giImage
    Vk.IMAGE_ASPECT_DEPTH_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
  _ <-
    recordScenePass
      cmd
      ex.drePipeline
      ex.dreVertexBuf
      ex.dreIndexBuf
      ex.dreIndexCount
      internalImg.aiView
      depthImg.giView
      iw
      ih
      packet
  cmdImageBarrier2
    cmd
    internalImg.aiImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_READ_BIT
  cmdImageBarrier2
    cmd
    targetImg
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
  let sub = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
      blitReg =
        Vk.ImageBlit
          sub
          (Vk.Offset3D 0 0 0, Vk.Offset3D (fromIntegral iw) (fromIntegral ih) 1)
          sub
          (Vk.Offset3D 0 0 0, Vk.Offset3D (fromIntegral dstW) (fromIntegral dstH) 1)
  Vk.cmdBlitImage
    cmd
    internalImg.aiImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    targetImg
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    (V.singleton blitReg)
    Vk.FILTER_LINEAR
  when aovCfg.aicEnabled $ do
    cmdImageBarrier2
      cmd
      internalImg.aiImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_READ_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
    cmdImageBarrier2
      cmd
      targetImg
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    recordAovInspector ex.dreAovPass cmd aovCfg internalImg.aiView targetImg dstW dstH
  pure
    RgFrameStats
      { rfsInternalWidth = iw
      , rfsInternalHeight = ih
      , rfsDisplayWidth = dstW
      , rfsDisplayHeight = dstH
      , rfsRenderScale = dr.drcRenderScale
      , rfsMipLodBias = dr.drcMipLodBias
      , rfsActivePasses = if aovCfg.aicEnabled then 4 else 3
      , rfsTransientUnaliasedBytes = pool.atpUnaliasedBytes
      , rfsTransientAliasedBytes = pool.atpAliasedBytes
      , rfsTransientSavedBytes = pool.atpSavedBytes
      , rfsTransientBlockCount = pool.atpBlockCount
      , rfsFrameGpuMs = 0.0
      , rfsAovEnabled = aovCfg.aicEnabled
      , rfsAovTarget = aovCfg.aicTargetName
      }

renderDualResFrameToRgba ::
  DualResRgExecutor ->
  RenderFramePacket ->
  AovInspectConfig ->
  IO (VS.Vector Word8, RgFrameStats)
renderDualResFrameToRgba ex packet aovCfg = do
  let ctx = ex.dreCtx
      dev = ctx.vcDevice
      cmd = ex.dreCmdBuf
  dr <- readIORef ex.dreDualRes
  dispImg <- readIORef ex.dreDisplayOutput
  rbBuf <- readIORef ex.dreReadback
  t0 <- getMonotonicTimeNSec
  Vk.resetCommandBuffer cmd zero
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  stats0 <-
    renderDualResFrameToTarget
      ex
      cmd
      dispImg.giImage
      dr.drcDisplayWidth
      dr.drcDisplayHeight
      packet
      aovCfg
  cmdImageBarrier2
    cmd
    dispImg.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_READ_BIT
  let copyReg =
        Vk.BufferImageCopy
          0
          0
          0
          (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
          (Vk.Offset3D 0 0 0)
          (Vk.Extent3D dr.drcDisplayWidth dr.drcDisplayHeight 1)
  Vk.cmdCopyImageToBuffer
    cmd
    dispImg.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    rbBuf.gbBuffer
    (V.singleton copyReg)
  Vk.endCommandBuffer cmd
  Vk.resetFences dev (V.singleton ex.dreFence)
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) ex.dreFence
  _ <- Vk.waitForFences dev (V.singleton ex.dreFence) True maxBound
  t1 <- getMonotonicTimeNSec
  let numBytes = fromIntegral (dr.drcDisplayWidth * dr.drcDisplayHeight * 4)
  ptr <- Vk.mapMemory dev rbBuf.gbMemory 0 rbBuf.gbSize zero
  mBuf <- VSM.new numBytes
  VSM.unsafeWith mBuf $ \dst -> copyBytes dst (castPtr ptr) numBytes
  pixels <- VS.unsafeFreeze mBuf
  Vk.unmapMemory dev rbBuf.gbMemory
  let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
  pure (pixels, stats0 {rfsFrameGpuMs = ms})

destroyDualResRgExecutor :: DualResRgExecutor -> IO ()
destroyDualResRgExecutor ex = do
  let ctx = ex.dreCtx
      dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  Vk.destroyFence dev ex.dreFence Nothing
  Vk.freeCommandBuffers dev ctx.vcCommandPool (V.singleton ex.dreCmdBuf)
  readIORef ex.dreTransientPool >>= freeAliasedPool ctx
  readIORef ex.dreInternalDepth >>= destroyImage ctx
  readIORef ex.dreDisplayOutput >>= destroyImage ctx
  readIORef ex.dreReadback >>= destroyBuffer ctx
  destroyAovInspectorPass ex.dreAovPass
  destroyStaticPbrPipeline ctx ex.drePipeline
  destroyBuffer ctx ex.dreIndexBuf
  destroyBuffer ctx ex.dreVertexBuf
  destroyImage ctx ex.dreWhiteTex
  destroyBuffer ctx ex.dreCameraUbo
