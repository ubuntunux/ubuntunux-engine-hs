{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Ubx.Render.Vk.Offscreen
  ( VkOffscreenRenderer (..)
  , createOffscreenRenderer
  , attachOffscreenMeshCache
  , destroyOffscreenRenderer
  , renderOffscreenFrame
  , renderOffscreenFrameRgba
  , recordScenePass
  , uploadCameraUniform
  )
where

import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (sizeOf)
import Ubx.Core.Math (Vec3 (..), Vec4 (..), safeNormalize)
import Ubx.Core.Schema
import Ubx.Render.Capture (computeViewProjCamRel, encodeRgba8Png, projectEntityBboxes)
import Ubx.Render.MeshAssets (LoadedMeshData (..))
import Ubx.Render.Types
import Ubx.Render.Vk.Context
import Ubx.Render.Vk.MeshCache (GpuMeshCache, recordMultiMeshScenePass)
import Ubx.Render.Vk.Pipeline
import Ubx.Render.Vk.Resources
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data VkOffscreenRenderer = VkOffscreenRenderer
  { vorCtx :: !VkContext
  , vorWidth :: !Word32
  , vorHeight :: !Word32
  , vorShaderSource :: !Text
  , vorColorImg :: !GpuImage
  , vorDepthImg :: !GpuImage
  , vorReadback :: !GpuBuffer
  , vorCameraUbo :: !GpuBuffer
  , vorWhiteTex :: !GpuImage
  , vorVertexBuf :: !GpuBuffer
  , vorIndexBuf :: !GpuBuffer
  , vorIndexCount :: !Word32
  , vorPipeline :: !StaticPbrPipeline
  , vorQueryPool :: !Vk.QueryPool
  , vorMeshCache :: !(IORef (Maybe GpuMeshCache))
  }

attachOffscreenMeshCache :: VkOffscreenRenderer -> GpuMeshCache -> IO ()
attachOffscreenMeshCache r mc = writeIORef r.vorMeshCache (Just mc)

createOffscreenRenderer ::
  VkContext ->
  Word32 ->
  Word32 ->
  ShaderBinaryPair ->
  LoadedMeshData ->
  IO VkOffscreenRenderer
createOffscreenRenderer ctx w h shaders mesh = do
  let colorFmt = Vk.FORMAT_R8G8B8A8_UNORM
      depthFmt = Vk.FORMAT_D32_SFLOAT
  colorImg <-
    createImage2D
      ctx
      w
      h
      colorFmt
      (Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  depthImg <-
    createImage2D ctx w h depthFmt Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT Vk.IMAGE_ASPECT_DEPTH_BIT
  let rbSize = fromIntegral w * fromIntegral h * 4
  readback <-
    createBuffer
      ctx
      rbSize
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  camUbo <-
    createBuffer
      ctx
      160
      Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  whiteTex <- createWhiteTexture ctx
  vBuf <- createStorableBuffer ctx mesh.lmdVertices Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
  iBuf <- createStorableBuffer ctx mesh.lmdIndices Vk.BUFFER_USAGE_INDEX_BUFFER_BIT
  pipe <- createStaticPbrPipeline ctx shaders colorFmt depthFmt
  bindDescriptors ctx pipe camUbo whiteTex
  let qpInfo :: Vk.QueryPoolCreateInfo '[]
      qpInfo = zero {Vk.queryType = Vk.QUERY_TYPE_TIMESTAMP, Vk.queryCount = 2}
  qp <- Vk.createQueryPool ctx.vcDevice qpInfo Nothing
  mcRef <- newIORef Nothing
  pure $
    VkOffscreenRenderer
      ctx
      w
      h
      shaders.sbpSourceLabel
      colorImg
      depthImg
      readback
      camUbo
      whiteTex
      vBuf
      iBuf
      (fromIntegral (length mesh.lmdIndices))
      pipe
      qp
      mcRef

createStorableBuffer :: VS.Storable a => VkContext -> [a] -> Vk.BufferUsageFlags -> IO GpuBuffer
createStorableBuffer ctx xs usage = do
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

createWhiteTexture :: VkContext -> IO GpuImage
createWhiteTexture ctx = do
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
  oneShot ctx $ \cmd -> do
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
    let copyRegion =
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
      (V.singleton copyRegion)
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
  destroyBuffer ctx staging
  pure img

bindDescriptors :: VkContext -> StaticPbrPipeline -> GpuBuffer -> GpuImage -> IO ()
bindDescriptors ctx pipe camUbo tex = do
  let bufInfo = Vk.DescriptorBufferInfo camUbo.gbBuffer 0 160
      imgInfo = Vk.DescriptorImageInfo pipe.sppSampler tex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      w0 :: Vk.WriteDescriptorSet '[]
      w0 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.bufferInfo = V.singleton bufInfo
          }
      w1 :: Vk.WriteDescriptorSet '[]
      w1 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo = V.singleton imgInfo
          }
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [SomeStruct w0, SomeStruct w1]) V.empty

oneShot :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
oneShot ctx action = do
  let alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers ctx.vcDevice alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  action cmd
  Vk.endCommandBuffer cmd
  fence <- Vk.createFence ctx.vcDevice zero Nothing
  let submit :: Vk.SubmitInfo '[]
      submit = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) fence
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton fence) True maxBound
  Vk.destroyFence ctx.vcDevice fence Nothing
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds

uploadCameraUniform :: VkContext -> GpuBuffer -> CameraState -> Word32 -> Word32 -> IO ()
uploadCameraUniform ctx ubo cam w h = do
  let (view, vp) = computeViewProjCamRel cam w h
      sunDir = safeNormalize cam.camSunDir
      dat =
        CameraUniformData
          vp
          view
          (Vec4 sunDir.v3x sunDir.v3y sunDir.v3z cam.camSunIntensity)
          (Vec4 cam.camPosition.v3x cam.camPosition.v3y cam.camPosition.v3z 0.0)
  ptr <- Vk.mapMemory ctx.vcDevice ubo.gbMemory 0 160 zero
  pokeArray (castPtr ptr :: Ptr CameraUniformData) [dat]
  Vk.unmapMemory ctx.vcDevice ubo.gbMemory

recordScenePass ::
  Vk.CommandBuffer ->
  StaticPbrPipeline ->
  GpuBuffer ->
  GpuBuffer ->
  Word32 ->
  Vk.ImageView ->
  Vk.ImageView ->
  Word32 ->
  Word32 ->
  RenderFramePacket ->
  IO (Word32, Word32)
recordScenePass cmd pipe vBuf iBuf idxCount colorView depthView w h packet = do
  let clearCol =
        Vk.Float32
          packet.rfpClearColor.v4x
          packet.rfpClearColor.v4y
          packet.rfpClearColor.v4z
          packet.rfpClearColor.v4w
      colorAtt :: Vk13.RenderingAttachmentInfo '[]
      colorAtt =
        zero
          { Vk13.imageView = colorView
          , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
          , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
          , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
          , Vk13.clearValue = Vk.Color clearCol
          }
      depthAtt :: Vk13.RenderingAttachmentInfo '[]
      depthAtt =
        zero
          { Vk13.imageView = depthView
          , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
          , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
          , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_DONT_CARE
          , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
          }
      renderInfo :: Vk13.RenderingInfo '[]
      renderInfo =
        zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton (SomeStruct colorAtt)
          , Vk13.depthAttachment = Just (SomeStruct depthAtt)
          }
  Vk13.cmdBeginRendering cmd renderInfo
  Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral h) 0.0 1.0))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)))
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe.sppPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_GRAPHICS
    pipe.sppPipelineLayout
    0
    (V.singleton pipe.sppDescSet)
    V.empty
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton vBuf.gbBuffer) (V.singleton 0)
  Vk.cmdBindIndexBuffer cmd iBuf.gbBuffer 0 Vk.INDEX_TYPE_UINT32
  mapM_ (drawOne cmd pipe idxCount) packet.rfpDraws
  Vk13.cmdEndRendering cmd
  let draws = fromIntegral (length packet.rfpDraws) :: Word32
      tris = draws * (idxCount `div` 3)
  pure (draws, tris)

drawOne :: Vk.CommandBuffer -> StaticPbrPipeline -> Word32 -> DrawItem -> IO ()
drawOne cmd pipe idxCount d = do
  let pc = DrawPushConstants d.diCameraRelativeMatrix d.diBaseColorFactor d.diPbrParams
  with pc $ \p ->
    Vk.cmdPushConstants
      cmd
      pipe.sppPipelineLayout
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      0
      96
      (castPtr p)
  Vk.cmdDrawIndexed cmd idxCount 1 0 0 0

renderOffscreenFrame :: VkOffscreenRenderer -> RenderFramePacket -> IO OffscreenFrameResult
renderOffscreenFrame r packet = fst <$> renderOffscreenFrameRgba r packet

renderOffscreenFrameRgba ::
  VkOffscreenRenderer -> RenderFramePacket -> IO (OffscreenFrameResult, VS.Vector Word8)
renderOffscreenFrameRgba r packet = do
  let ctx = r.vorCtx
  uploadCameraUniform ctx r.vorCameraUbo packet.rfpCamera r.vorWidth r.vorHeight
  let alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers ctx.vcDevice alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  Vk.cmdResetQueryPool cmd r.vorQueryPool 0 2
  Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_TOP_OF_PIPE_BIT r.vorQueryPool 0
  cmdImageBarrier2
    cmd
    r.vorColorImg.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
  cmdImageBarrier2
    cmd
    r.vorDepthImg.giImage
    Vk.IMAGE_ASPECT_DEPTH_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
  mCache <- readIORef r.vorMeshCache
  (drawCount, triCount) <- case mCache of
    Just mc ->
      recordMultiMeshScenePass
        cmd
        r.vorPipeline
        mc
        r.vorColorImg.giView
        r.vorDepthImg.giView
        r.vorWidth
        r.vorHeight
        packet
    Nothing ->
      recordScenePass
        cmd
        r.vorPipeline
        r.vorVertexBuf
        r.vorIndexBuf
        r.vorIndexCount
        r.vorColorImg.giView
        r.vorDepthImg.giView
        r.vorWidth
        r.vorHeight
        packet
  cmdImageBarrier2
    cmd
    r.vorColorImg.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_READ_BIT
  let copyReg =
        Vk.BufferImageCopy
          0
          0
          0
          (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
          (Vk.Offset3D 0 0 0)
          (Vk.Extent3D r.vorWidth r.vorHeight 1)
  Vk.cmdCopyImageToBuffer
    cmd
    r.vorColorImg.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    r.vorReadback.gbBuffer
    (V.singleton copyReg)
  Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT r.vorQueryPool 1
  Vk.endCommandBuffer cmd

  fence <- Vk.createFence ctx.vcDevice zero Nothing
  let submit :: Vk.SubmitInfo '[]
      submit = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) fence
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton fence) True maxBound
  Vk.destroyFence ctx.vcDevice fence Nothing

  tsList <- allocaArray 2 $ \(pTs :: Ptr Word64) -> do
    _ <-
      Vk.getQueryPoolResults ctx.vcDevice r.vorQueryPool 0 2 16 (castPtr pTs) 8 Vk.QUERY_RESULT_64_BIT
    peekArray 2 pTs
  let gpuMs = case tsList of
        [t0, t1] | t1 >= t0 -> fromIntegral (t1 - t0) * ctx.vcTimestampPeriodNs / 1e6
        _ -> 0.0

  ptr <- Vk.mapMemory ctx.vcDevice r.vorReadback.gbMemory 0 r.vorReadback.gbSize zero
  let numBytes = fromIntegral r.vorReadback.gbSize
  mBuf <- VSM.new numBytes
  VSM.unsafeWith mBuf $ \dst -> copyBytes dst (castPtr ptr) numBytes
  pixels <- VS.unsafeFreeze mBuf
  Vk.unmapMemory ctx.vcDevice r.vorReadback.gbMemory
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds

  vc <- readValidationCounters ctx
  let png = encodeRgba8Png r.vorWidth r.vorHeight pixels
      bboxes = projectEntityBboxes packet r.vorWidth r.vorHeight
      tel =
        OffscreenRenderTelemetry
          { ortDeviceName = ctx.vcDeviceName
          , ortWidth = r.vorWidth
          , ortHeight = r.vorHeight
          , ortDrawCount = drawCount
          , ortTriangleCount = triCount
          , ortGpuFrameMs = gpuMs
          , ortValidationErrors = vc.vcErrors
          , ortValidationWarnings = vc.vcWarnings
          , ortShaderSource = r.vorShaderSource
          , ortBboxes = bboxes
          }
  pure (OffscreenFrameResult png tel, pixels)

destroyOffscreenRenderer :: VkOffscreenRenderer -> IO ()
destroyOffscreenRenderer r = do
  let ctx = r.vorCtx
  Vk.deviceWaitIdle ctx.vcDevice
  Vk.destroyQueryPool ctx.vcDevice r.vorQueryPool Nothing
  destroyStaticPbrPipeline ctx r.vorPipeline
  destroyBuffer ctx r.vorIndexBuf
  destroyBuffer ctx r.vorVertexBuf
  destroyImage ctx r.vorWhiteTex
  destroyBuffer ctx r.vorCameraUbo
  destroyBuffer ctx r.vorReadback
  destroyImage ctx r.vorDepthImg
  destroyImage ctx r.vorColorImg
