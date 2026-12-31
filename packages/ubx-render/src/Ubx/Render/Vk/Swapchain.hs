{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | SDL2 + Vulkan 1.3 `DynamicRendering` windowed swapchain presenter (`flag native-window`).
module Ubx.Render.Vk.Swapchain
  ( VkWindowedRenderer (..)
  , createWindowedRenderer
  , createWindowedRendererWithMode
  , toggleWindowBorderless
  , windowedExtentWH
  , attachWindowedMeshCache
  , renderWindowedFrame
  , renderWindowedFrameWithRg
  , renderWindowedFrameWithFullGfx
  , destroyWindowedRenderer
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString, packCString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word64)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr)
import Foreign.Storable (sizeOf)
import SDL qualified
import SDL.Video.Vulkan qualified as SdlVk
import Ubx.Core.Schema (RenderFramePacket (..))
import Ubx.Render.MeshAssets (LoadedMeshData (..))
import Ubx.Render.Passes.AovInspector (AovInspectConfig)
import Ubx.Render.Types (RendererConfig (..), ShaderBinaryPair (..))
import Ubx.Render.UltraShowcase (ShowcaseFrameInputs)
import Ubx.Render.Vk.Context
import Ubx.Render.Vk.FullGfxRecord (recordFullGfxUltraFrame)
import Ubx.Render.Vk.FullGfxRuntime
  ( FullGraphicsRuntime (..)
  , readFullGfxFrameResult
  , uploadFullGfxFrameInputs
  )
import Ubx.Render.Vk.FullGfxTypes (FullGfxFrameResult, FullGfxOutput (..))
import Ubx.Render.Vk.MeshCache (GpuMeshCache, recordMultiMeshScenePass)
import Ubx.Render.Vk.Offscreen (recordScenePass, uploadCameraUniform)
import Ubx.Render.Vk.Pipeline
import Ubx.Render.Vk.Resources
import Ubx.Render.Vk.RgExecutor (DualResRgExecutor, RgFrameStats, renderDualResFrameToTarget)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Extensions.VK_KHR_surface qualified as Surf
import Vulkan.Extensions.VK_KHR_swapchain qualified as Swap
import Vulkan.Zero (zero)

data VkWindowedRenderer = VkWindowedRenderer
  { vwrWindow :: !SDL.Window
  , vwrCtx :: !VkContext
  , vwrSurface :: !Surf.SurfaceKHR
  , vwrSwapchain :: !Swap.SwapchainKHR
  , vwrFormat :: !Vk.Format
  , vwrExtent :: !Vk.Extent2D
  , vwrImages :: ![Vk.Image]
  , vwrViews :: ![Vk.ImageView]
  , vwrDepthImg :: !GpuImage
  , vwrCameraUbo :: !GpuBuffer
  , vwrWhiteTex :: !GpuImage
  , vwrVertexBuf :: !GpuBuffer
  , vwrIndexBuf :: !GpuBuffer
  , vwrIndexCount :: !Word32
  , vwrPipeline :: !StaticPbrPipeline
  , vwrImageAvailSem :: !Vk.Semaphore
  , vwrRenderDoneSem :: !Vk.Semaphore
  , vwrInFlightFence :: !Vk.Fence
  , vwrMeshCache :: !(IORef (Maybe GpuMeshCache))
  }

attachWindowedMeshCache :: VkWindowedRenderer -> GpuMeshCache -> IO ()
attachWindowedMeshCache r mc = writeIORef r.vwrMeshCache (Just mc)

windowedExtentWH :: VkWindowedRenderer -> (Word32, Word32)
windowedExtentWH r =
  let Vk.Extent2D ew eh = r.vwrExtent
   in (ew, eh)

createWindowedRenderer ::
  RendererConfig ->
  ShaderBinaryPair ->
  LoadedMeshData ->
  IO (Either Text VkWindowedRenderer)
createWindowedRenderer cfg = createWindowedRendererWithMode cfg "borderless" Nothing

createWindowedRendererWithMode ::
  RendererConfig ->
  Text ->
  Maybe Int ->
  ShaderBinaryPair ->
  LoadedMeshData ->
  IO (Either Text VkWindowedRenderer)
createWindowedRendererWithMode cfg modeStr mMonIdx shaders mesh = do
  SDL.initialize [SDL.InitVideo]
  displays <- SDL.getDisplays
  let pickDisp [] = Nothing
      pickDisp ds@(d0 : _) = case mMonIdx of
        Just idx | idx >= 0 && idx < length ds -> Just (ds !! idx)
        _ ->
          let orig = [d | d <- ds, let SDL.P (SDL.V2 x y) = SDL.displayBoundsPosition d, x == 0 && y == 0]
           in case orig of
                (d : _) -> Just d
                [] -> Just d0
      mDisp = pickDisp displays
      (pos, sz) = case mDisp of
        Just d ->
          let SDL.P (SDL.V2 dx dy) = SDL.displayBoundsPosition d
              SDL.V2 dw dh = SDL.displayBoundsSize d
           in (SDL.Absolute (SDL.P (SDL.V2 dx dy)), SDL.V2 dw dh)
        Nothing -> (SDL.Wherever, SDL.V2 (fromIntegral cfg.rcWidth) (fromIntegral cfg.rcHeight))
      isBorderless = modeStr /= "windowed" && modeStr /= "exclusive"
      isExclusive = modeStr == "exclusive"
      winMode
        | isExclusive = SDL.Fullscreen
        | isBorderless = SDL.FullscreenDesktop
        | otherwise = SDL.Windowed
      winCfg =
        SDL.defaultWindow
          { SDL.windowInitialSize =
              if isBorderless || isExclusive
                then sz
                else SDL.V2 (fromIntegral cfg.rcWidth) (fromIntegral cfg.rcHeight)
          , SDL.windowPosition = pos
          , SDL.windowBorder = not isBorderless
          , SDL.windowMode = winMode
          , SDL.windowGraphicsContext = SDL.VulkanContext
          , SDL.windowResizable = True
          }
  win <- SDL.createWindow cfg.rcAppName winCfg
  extPtrs <- SdlVk.vkGetInstanceExtensions win
  extBytes :: [ByteString] <- mapM packCString extPtrs
  eCtx <- createVkContext cfg extBytes True
  case eCtx of
    Left err -> do
      SDL.destroyWindow win
      SDL.quit
      pure (Left err)
    Right ctx -> do
      surfPtr <- SdlVk.vkCreateSurface win (castPtr (Vk.instanceHandle ctx.vcInstance))
      let surf = Surf.SurfaceKHR surfPtr
      caps <- Surf.getPhysicalDeviceSurfaceCapabilitiesKHR ctx.vcPhysicalDevice surf
      (_, formats) <- Surf.getPhysicalDeviceSurfaceFormatsKHR ctx.vcPhysicalDevice surf
      let fmt =
            case V.toList formats of
              (f : _) -> f.format
              [] -> Vk.FORMAT_B8G8R8A8_UNORM
          cs =
            case V.toList formats of
              (f : _) -> f.colorSpace
              [] -> Surf.COLOR_SPACE_SRGB_NONLINEAR_KHR
          extent =
            if caps.currentExtent.width /= maxBound
              then caps.currentExtent
              else Vk.Extent2D cfg.rcWidth cfg.rcHeight
          imgCount =
            max
              2
              ( min
                  (Surf.minImageCount caps + 1)
                  (if Surf.maxImageCount caps == 0 then 3 else Surf.maxImageCount caps)
              )
          scInfo :: Swap.SwapchainCreateInfoKHR '[]
          scInfo =
            zero
              { Swap.surface = surf
              , Swap.minImageCount = imgCount
              , Swap.imageFormat = fmt
              , Swap.imageColorSpace = cs
              , Swap.imageExtent = extent
              , Swap.imageArrayLayers = 1
              , Swap.imageUsage = Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
              , Swap.imageSharingMode = Vk.SHARING_MODE_EXCLUSIVE
              , Swap.preTransform = Surf.currentTransform caps
              , Swap.compositeAlpha = Surf.COMPOSITE_ALPHA_OPAQUE_BIT_KHR
              , Swap.presentMode = Surf.PRESENT_MODE_FIFO_KHR
              , Swap.clipped = True
              }
      sc <- Swap.createSwapchainKHR ctx.vcDevice scInfo Nothing
      (_, imgsV) <- Swap.getSwapchainImagesKHR ctx.vcDevice sc
      let imgs = V.toList imgsV
      views <- mapM (\i -> createImageView2D ctx i fmt Vk.IMAGE_ASPECT_COLOR_BIT) imgs
      let depthFmt = Vk.FORMAT_D32_SFLOAT
      depthImg <-
        createImage2D
          ctx
          extent.width
          extent.height
          depthFmt
          Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
          Vk.IMAGE_ASPECT_DEPTH_BIT
      camUbo <-
        createBuffer
          ctx
          160
          Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT
          (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
      whiteTex <- createDummyTex ctx
      vBuf <- uploadListBuf ctx mesh.lmdVertices Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
      iBuf <- uploadListBuf ctx mesh.lmdIndices Vk.BUFFER_USAGE_INDEX_BUFFER_BIT
      pipe <- createStaticPbrPipeline ctx shaders fmt depthFmt
      bindTexDesc ctx pipe camUbo whiteTex
      imgAvail <- Vk.createSemaphore ctx.vcDevice zero Nothing
      rendDone <- Vk.createSemaphore ctx.vcDevice zero Nothing
      fence <- Vk.createFence ctx.vcDevice (zero {Vk.flags = Vk.FENCE_CREATE_SIGNALED_BIT}) Nothing
      mcRef <- newIORef Nothing
      pure
        $ Right
        $ VkWindowedRenderer
          win
          ctx
          surf
          sc
          fmt
          extent
          imgs
          views
          depthImg
          camUbo
          whiteTex
          vBuf
          iBuf
          (fromIntegral (length mesh.lmdIndices))
          pipe
          imgAvail
          rendDone
          fence
          mcRef

toggleWindowBorderless :: SDL.Window -> Bool -> IO Bool
toggleWindowBorderless win currentlyBorderless =
  if currentlyBorderless
    then do
      SDL.setWindowMode win SDL.Windowed
      SDL.windowBordered win SDL.$= True
      pure False
    else do
      SDL.windowBordered win SDL.$= False
      SDL.setWindowMode win SDL.FullscreenDesktop
      pure True

uploadListBuf :: VS.Storable a => VkContext -> [a] -> Vk.BufferUsageFlags -> IO GpuBuffer
uploadListBuf ctx xs usage = do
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

createDummyTex :: VkContext -> IO GpuImage
createDummyTex ctx = do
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
  uploadBufferBytes ctx staging "\255\255\255\255"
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
  Vk.cmdCopyBufferToImage
    cmd
    staging.gbBuffer
    img.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    ( V.singleton
        ( Vk.BufferImageCopy
            0
            0
            0
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D 1 1 1)
        )
    )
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
  f <- Vk.createFence ctx.vcDevice zero Nothing
  Vk.queueSubmit
    ctx.vcGraphicsQueue
    ( V.singleton
        ( SomeStruct
            (zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)} :: Vk.SubmitInfo '[])
        )
    )
    f
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton f) True maxBound
  Vk.destroyFence ctx.vcDevice f Nothing
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds
  destroyBuffer ctx staging
  pure img

bindTexDesc :: VkContext -> StaticPbrPipeline -> GpuBuffer -> GpuImage -> IO ()
bindTexDesc ctx pipe camUbo tex = do
  let w0 :: Vk.WriteDescriptorSet '[]
      w0 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo camUbo.gbBuffer 0 160)
          }
      w1 :: Vk.WriteDescriptorSet '[]
      w1 =
        zero
          { Vk.dstSet = pipe.sppDescSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton
                (Vk.DescriptorImageInfo pipe.sppSampler tex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [SomeStruct w0, SomeStruct w1]) V.empty

renderWindowedFrame :: VkWindowedRenderer -> RenderFramePacket -> IO ()
renderWindowedFrame r packet = do
  let ctx = r.vwrCtx
      w = r.vwrExtent.width
      h = r.vwrExtent.height
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True (maxBound :: Word64)
  Vk.resetFences ctx.vcDevice (V.singleton r.vwrInFlightFence)
  (_, idx) <- Swap.acquireNextImageKHR ctx.vcDevice r.vwrSwapchain maxBound r.vwrImageAvailSem zero
  let img = r.vwrImages !! fromIntegral idx
      view = r.vwrViews !! fromIntegral idx
  uploadCameraUniform ctx r.vwrCameraUbo packet.rfpCamera w h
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
  cmdImageBarrier2
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
  cmdImageBarrier2
    cmd
    r.vwrDepthImg.giImage
    Vk.IMAGE_ASPECT_DEPTH_BIT
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
  mCache <- readIORef r.vwrMeshCache
  _ <- case mCache of
    Just mc ->
      recordMultiMeshScenePass cmd r.vwrPipeline mc view r.vwrDepthImg.giView w h packet
    Nothing ->
      recordScenePass
        cmd
        r.vwrPipeline
        r.vwrVertexBuf
        r.vwrIndexBuf
        r.vwrIndexCount
        view
        r.vwrDepthImg.giView
        w
        h
        packet
  cmdImageBarrier2
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_PRESENT_SRC_KHR
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_BOTTOM_OF_PIPE_BIT
    zero
  Vk.endCommandBuffer cmd

  let submit :: Vk.SubmitInfo '[]
      submit =
        zero
          { Vk.waitSemaphores = V.singleton r.vwrImageAvailSem
          , Vk.waitDstStageMask = V.singleton Vk.PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
          , Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)
          , Vk.signalSemaphores = V.singleton r.vwrRenderDoneSem
          }
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) r.vwrInFlightFence
  let present :: Swap.PresentInfoKHR '[]
      present =
        zero
          { Swap.waitSemaphores = V.singleton r.vwrRenderDoneSem
          , Swap.swapchains = V.singleton r.vwrSwapchain
          , Swap.imageIndices = V.singleton idx
          }
  _ <- Swap.queuePresentKHR ctx.vcGraphicsQueue present
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True maxBound
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds

-- | Present a frame driven by the unified Dual-Resolution `RenderGraph` executor (`Phase 7-A`).
renderWindowedFrameWithRg ::
  VkWindowedRenderer ->
  DualResRgExecutor ->
  RenderFramePacket ->
  AovInspectConfig ->
  IO RgFrameStats
renderWindowedFrameWithRg r ex packet aovCfg = do
  let ctx = r.vwrCtx
      w = r.vwrExtent.width
      h = r.vwrExtent.height
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True (maxBound :: Word64)
  Vk.resetFences ctx.vcDevice (V.singleton r.vwrInFlightFence)
  (_, idx) <- Swap.acquireNextImageKHR ctx.vcDevice r.vwrSwapchain maxBound r.vwrImageAvailSem zero
  let img = r.vwrImages !! fromIntegral idx
      alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers ctx.vcDevice alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  stats <- renderDualResFrameToTarget ex cmd img w h packet aovCfg
  cmdImageBarrier2
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_PRESENT_SRC_KHR
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_BOTTOM_OF_PIPE_BIT
    zero
  Vk.endCommandBuffer cmd
  let submit :: Vk.SubmitInfo '[]
      submit =
        zero
          { Vk.waitSemaphores = V.singleton r.vwrImageAvailSem
          , Vk.waitDstStageMask = V.singleton Vk.PIPELINE_STAGE_TRANSFER_BIT
          , Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)
          , Vk.signalSemaphores = V.singleton r.vwrRenderDoneSem
          }
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) r.vwrInFlightFence
  let present :: Swap.PresentInfoKHR '[]
      present =
        zero
          { Swap.waitSemaphores = V.singleton r.vwrRenderDoneSem
          , Swap.swapchains = V.singleton r.vwrSwapchain
          , Swap.imageIndices = V.singleton idx
          }
  _ <- Swap.queuePresentKHR ctx.vcGraphicsQueue present
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True maxBound
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds
  pure stats

-- | Present a frame driven by the unified `StoneAge Ultra` `FullGraphicsRuntime`.
renderWindowedFrameWithFullGfx ::
  VkWindowedRenderer ->
  FullGraphicsRuntime ->
  ShowcaseFrameInputs ->
  IO FullGfxFrameResult
renderWindowedFrameWithFullGfx r rt fi = do
  let ctx = r.vwrCtx
      isSrgb = r.vwrFormat `elem` [Vk.FORMAT_B8G8R8A8_SRGB, Vk.FORMAT_R8G8B8A8_SRGB]
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True (maxBound :: Word64)
  Vk.resetFences ctx.vcDevice (V.singleton r.vwrInFlightFence)
  (_, idx) <- Swap.acquireNextImageKHR ctx.vcDevice r.vwrSwapchain maxBound r.vwrImageAvailSem zero
  let img = r.vwrImages !! fromIntegral idx
      view = r.vwrViews !! fromIntegral idx
  lutsBaked <- uploadFullGfxFrameInputs rt fi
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
  recordFullGfxUltraFrame cmd rt.fgrHandles fi lutsBaked (FullGfxSwapchain img view isSrgb)
  Vk.endCommandBuffer cmd
  let submit :: Vk.SubmitInfo '[]
      submit =
        zero
          { Vk.waitSemaphores = V.singleton r.vwrImageAvailSem
          , Vk.waitDstStageMask = V.singleton Vk.PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
          , Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)
          , Vk.signalSemaphores = V.singleton r.vwrRenderDoneSem
          }
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) r.vwrInFlightFence
  let present :: Swap.PresentInfoKHR '[]
      present =
        zero
          { Swap.waitSemaphores = V.singleton r.vwrRenderDoneSem
          , Swap.swapchains = V.singleton r.vwrSwapchain
          , Swap.imageIndices = V.singleton idx
          }
  _ <- Swap.queuePresentKHR ctx.vcGraphicsQueue present
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton r.vwrInFlightFence) True maxBound
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds
  writeIORef rt.fgrLutsBaked True
  readFullGfxFrameResult rt fi

destroyWindowedRenderer :: VkWindowedRenderer -> IO ()
destroyWindowedRenderer r = do
  let ctx = r.vwrCtx
  Vk.deviceWaitIdle ctx.vcDevice
  Vk.destroyFence ctx.vcDevice r.vwrInFlightFence Nothing
  Vk.destroySemaphore ctx.vcDevice r.vwrRenderDoneSem Nothing
  Vk.destroySemaphore ctx.vcDevice r.vwrImageAvailSem Nothing
  destroyStaticPbrPipeline ctx r.vwrPipeline
  destroyBuffer ctx r.vwrIndexBuf
  destroyBuffer ctx r.vwrVertexBuf
  destroyImage ctx r.vwrWhiteTex
  destroyBuffer ctx r.vwrCameraUbo
  destroyImage ctx r.vwrDepthImg
  mapM_ (\v -> Vk.destroyImageView ctx.vcDevice v Nothing) r.vwrViews
  Swap.destroySwapchainKHR ctx.vcDevice r.vwrSwapchain Nothing
  Surf.destroySurfaceKHR ctx.vcInstance r.vwrSurface Nothing
  destroyVkContext ctx
  SDL.destroyWindow r.vwrWindow
  SDL.quit
