{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Multi-mesh GPU cache keyed by `diMeshPath`, `.dds` (BC7/DX10 & `.tail.dds`) uploader,
-- `L1VramPool` real GPU budget enforcement, and `ZeroPopLod` selection (`Phase 7-B`).
module Ubx.Render.Vk.MeshCache
  ( GpuMeshEntry (..)
  , GpuMeshCache (..)
  , newGpuMeshCache
  , ensureMeshLoaded
  , preloadMeshesFromVfs
  , destroyGpuMeshCache
  , recordMultiMeshScenePass
  , uploadDdsTextureViaVfs
  , loadMaterialParamsViaVfs
  )
where

import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Foreign.Storable (sizeOf)
import Ubx.Core.Math (Mat4 (..), Vec3 (..), Vec4 (..), v3Length)
import Ubx.Core.Schema
  ( DdsImage (..)
  , DrawItem (..)
  , MaterialInstanceDoc (..)
  , RenderFramePacket (..)
  , VirtualAssetIo (..)
  , loadMaterialInstanceViaVfs
  , parseDdsDx10
  )
import Ubx.Render.MeshAssets (LoadedMeshData (..), loadMeshViaVfs, proceduralUnitCube)
import Ubx.Render.RenderGraph
  ( L1VramPool (..)
  , allocVramSlot
  , newL1VramPool
  , selectLodWithHysteresis
  )
import Ubx.Render.Types (DrawPushConstants (..))
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2)
import Ubx.Render.Vk.Pipeline (StaticPbrPipeline (..))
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

data GpuMeshEntry = GpuMeshEntry
  { gmeVertexBuf :: !GpuBuffer
  , gmeIndexBuf :: !GpuBuffer
  , gmeIndexCount :: !Word32
  , gmeVramBytes :: !Int
  }

data GpuMeshCache = GpuMeshCache
  { gmcCtx :: !VkContext
  , gmcFallback :: !GpuMeshEntry
  , gmcEntries :: !(IORef (Map Text GpuMeshEntry))
  , gmcVramPool :: !(IORef L1VramPool)
  , gmcTextures :: !(IORef (Map Text GpuImage))
  , gmcLodTiers :: !(IORef (Map Text Int))
  }

uploadMeshEntry :: VkContext -> LoadedMeshData -> IO GpuMeshEntry
uploadMeshEntry ctx mesh = do
  let vVec = VS.fromList mesh.lmdVertices
      iVec = VS.fromList mesh.lmdIndices
      vBytes = case mesh.lmdVertices of
        (v0 : _) -> fromIntegral (VS.length vVec * sizeOf v0)
        [] -> 16
      iBytes = fromIntegral (VS.length iVec * sizeOf (0 :: Word32))
  vBuf <-
    createBuffer
      ctx
      (max 16 vBytes)
      Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  vPtr <- Vk.mapMemory ctx.vcDevice vBuf.gbMemory 0 vBuf.gbSize zero
  pokeArray (castPtr vPtr) mesh.lmdVertices
  Vk.unmapMemory ctx.vcDevice vBuf.gbMemory

  iBuf <-
    createBuffer
      ctx
      (max 16 iBytes)
      Vk.BUFFER_USAGE_INDEX_BUFFER_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  iPtr <- Vk.mapMemory ctx.vcDevice iBuf.gbMemory 0 iBuf.gbSize zero
  pokeArray (castPtr iPtr) mesh.lmdIndices
  Vk.unmapMemory ctx.vcDevice iBuf.gbMemory

  pure
    (GpuMeshEntry vBuf iBuf (fromIntegral (length mesh.lmdIndices)) (fromIntegral (vBytes + iBytes)))

newGpuMeshCache :: VkContext -> Int -> LoadedMeshData -> IO GpuMeshCache
newGpuMeshCache ctx vramBudgetBytes fallbackMesh = do
  fb <- uploadMeshEntry ctx fallbackMesh
  entries <- newIORef Map.empty
  pool <- newIORef (newL1VramPool (max (fb.gmeVramBytes + 1024) vramBudgetBytes))
  texs <- newIORef Map.empty
  lods <- newIORef Map.empty
  pure (GpuMeshCache ctx fb entries pool texs lods)

-- | Lazily loads & caches a mesh through `VirtualAssetIo`, enforcing `L1VramPool` budget.
ensureMeshLoaded :: VirtualAssetIo -> GpuMeshCache -> Text -> IO GpuMeshEntry
ensureMeshLoaded vfs cache logicalPath = do
  m <- readIORef cache.gmcEntries
  case Map.lookup logicalPath m of
    Just hit -> pure hit
    Nothing -> do
      loaded <- loadMeshViaVfs vfs logicalPath
      let meshData = if null loaded.lmdIndices then proceduralUnitCube else loaded
          estBytes = max 64 (length meshData.lmdVertices * 32 + length meshData.lmdIndices * 4)
      pool <- readIORef cache.gmcVramPool
      case allocVramSlot logicalPath estBytes False pool of
        Left _ -> pure cache.gmcFallback
        Right pool' -> do
          entry <- uploadMeshEntry cache.gmcCtx meshData
          writeIORef cache.gmcVramPool pool'
          writeIORef cache.gmcEntries (Map.insert logicalPath entry m)
          pure entry

preloadMeshesFromVfs :: VirtualAssetIo -> GpuMeshCache -> [Text] -> IO ()
preloadMeshesFromVfs vfs cache = mapM_ (ensureMeshLoaded vfs cache)

-- | Uploads a DX10/BC7 `.dds` texture (preferring `.tail.dds` mip-tail if present) into VRAM.
uploadDdsTextureViaVfs :: VirtualAssetIo -> GpuMeshCache -> Text -> IO (Either Text GpuImage)
uploadDdsTextureViaVfs vfs cache logicalDds = do
  texMap <- readIORef cache.gmcTextures
  case Map.lookup logicalDds texMap of
    Just img -> pure (Right img)
    Nothing -> do
      let tailPath = T.replace ".dds" ".tail.dds" logicalDds
      hasTail <- vfs.vioExists tailPath
      let targetPath = if hasTail then tailPath else logicalDds
      eRaw <- vfs.vioReadBytes targetPath
      case eRaw of
        Left err -> pure (Left err)
        Right raw -> case parseDdsDx10 raw of
          Left err -> pure (Left err)
          Right dds -> do
            let (vkFmt, expectedMip0Bytes) = case dds.ddsDxgiFormat of
                  99 ->
                    ( Vk.FORMAT_BC7_SRGB_BLOCK
                    , fromIntegral (max 1 ((dds.ddsWidth + 3) `div` 4) * max 1 ((dds.ddsHeight + 3) `div` 4) * 16)
                    )
                  98 ->
                    ( Vk.FORMAT_BC7_UNORM_BLOCK
                    , fromIntegral (max 1 ((dds.ddsWidth + 3) `div` 4) * max 1 ((dds.ddsHeight + 3) `div` 4) * 16)
                    )
                  _ ->
                    ( Vk.FORMAT_R8G8B8A8_UNORM
                    , fromIntegral (max 4 dds.ddsWidth * max 4 dds.ddsHeight * 4)
                    )
                bytesLen = BS.length dds.ddsPayload
                imgW = max 4 dds.ddsWidth
                imgH = max 4 dds.ddsHeight
            pool <- readIORef cache.gmcVramPool
            case allocVramSlot logicalDds (max 16 bytesLen) hasTail pool of
              Left err -> pure (Left err)
              Right pool' -> do
                let ctx = cache.gmcCtx
                img <-
                  createImage2D
                    ctx
                    imgW
                    imgH
                    vkFmt
                    (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
                    Vk.IMAGE_ASPECT_COLOR_BIT
                if bytesLen >= expectedMip0Bytes && expectedMip0Bytes > 0
                  then do
                    let copyBytesLen = expectedMip0Bytes
                    staging <-
                      createBuffer
                        ctx
                        (fromIntegral copyBytesLen)
                        Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
                        (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
                    uploadBufferBytes ctx staging (BS.take copyBytesLen dds.ddsPayload)
                    submitOneShot ctx $ \cmd -> do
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
                              (Vk.Extent3D imgW imgH 1)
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
                  else do
                    submitOneShot ctx $ \cmd ->
                      cmdImageBarrier2
                        cmd
                        img.giImage
                        Vk.IMAGE_ASPECT_COLOR_BIT
                        Vk.IMAGE_LAYOUT_UNDEFINED
                        Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
                        Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
                        zero
                        Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
                        Vk13.ACCESS_2_SHADER_READ_BIT
                writeIORef cache.gmcVramPool pool'
                writeIORef cache.gmcTextures (Map.insert logicalDds img texMap)
                pure (Right img)

submitOneShot :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
submitOneShot ctx action = do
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

loadMaterialParamsViaVfs :: VirtualAssetIo -> Text -> IO (Vec4, Vec4)
loadMaterialParamsViaVfs vfs matPath = do
  eDoc <- loadMaterialInstanceViaVfs vfs matPath
  pure $ case eDoc of
    Right d -> (d.midBaseColor, Vec4 d.midRoughness d.midMetallic 1.0 0.0)
    Left _ -> (Vec4 1 1 1 1, Vec4 0.45 0.35 1.0 0.0)

-- | Records a DynamicRendering PBR pass binding EACH `DrawItem`'s distinct VB/IB mesh from `GpuMeshCache`.
recordMultiMeshScenePass ::
  Vk.CommandBuffer ->
  StaticPbrPipeline ->
  GpuMeshCache ->
  Vk.ImageView ->
  Vk.ImageView ->
  Word32 ->
  Word32 ->
  RenderFramePacket ->
  IO (Word32, Word32)
recordMultiMeshScenePass cmd pipe cache colorView depthView w h packet = do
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
  meshMap <- readIORef cache.gmcEntries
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
  triSum <-
    foldl
      ( \accIO d -> do
          acc <- accIO
          let entry = Map.findWithDefault cache.gmcFallback d.diMeshPath meshMap
              c3 = d.diCameraRelativeMatrix.mCol3
              camDist = v3Length (Vec3 c3.v4x c3.v4y c3.v4z)
              ssePx = fromIntegral h * 1.5 / max 0.5 camDist
          lodMap <- readIORef cache.gmcLodTiers
          let prevLod = Map.findWithDefault 0 d.diMeshPath lodMap
              (newLod, _dither) = selectLodWithHysteresis prevLod ssePx
          writeIORef cache.gmcLodTiers (Map.insert d.diMeshPath newLod lodMap)
          let pc = DrawPushConstants d.diCameraRelativeMatrix d.diBaseColorFactor d.diPbrParams
          Vk.cmdBindVertexBuffers cmd 0 (V.singleton entry.gmeVertexBuf.gbBuffer) (V.singleton 0)
          Vk.cmdBindIndexBuffer cmd entry.gmeIndexBuf.gbBuffer 0 Vk.INDEX_TYPE_UINT32
          with pc $ \p ->
            Vk.cmdPushConstants
              cmd
              pipe.sppPipelineLayout
              (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
              0
              96
              (castPtr p)
          Vk.cmdDrawIndexed cmd entry.gmeIndexCount 1 0 0 0
          pure (acc + entry.gmeIndexCount `div` 3)
      )
      (pure 0)
      packet.rfpDraws
  Vk13.cmdEndRendering cmd
  pure (fromIntegral (length packet.rfpDraws), triSum)

destroyGpuMeshCache :: GpuMeshCache -> IO ()
destroyGpuMeshCache cache = do
  let ctx = cache.gmcCtx
  entries <- readIORef cache.gmcEntries
  mapM_
    (\e -> destroyBuffer ctx e.gmeVertexBuf >> destroyBuffer ctx e.gmeIndexBuf)
    (Map.elems entries)
  destroyBuffer ctx cache.gmcFallback.gmeVertexBuf
  destroyBuffer ctx cache.gmcFallback.gmeIndexBuf
  texs <- readIORef cache.gmcTextures
  mapM_ (destroyImage ctx) (Map.elems texs)
