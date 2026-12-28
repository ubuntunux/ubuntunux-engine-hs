{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Unified device-local mega vertex/index buffer arena (`Phase 7-B`, `ADR-008`).
module Ubx.Render.Vk.Arena
  ( MeshArenaSlice (..)
  , GeometryArena (..)
  , createGeometryArena
  , appendMeshToArena
  , destroyGeometryArena
  , MinZPushConstants (..)
  , CullPushConstants (..)
  , createComputePipe
  )
where

import Control.Monad (when)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Aabb (..), Vec3 (..), Vec4 (..), v3Max, v3Min)
import Ubx.Render.MeshAssets (LoadedMeshData (..))
import Ubx.Render.Types (StaticVertex (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), createBuffer, destroyBuffer)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

data MeshArenaSlice = MeshArenaSlice
  { masVertexOffset :: !Int32
  , masFirstIndex :: !Word32
  , masIndexCount :: !Word32
  , masLocalAabb :: !Aabb
  }
  deriving stock (Eq, Show)

data GeometryArena = GeometryArena
  { gaVertexBuffer :: !GpuBuffer
  , gaIndexBuffer :: !GpuBuffer
  , gaVertexCursor :: !(IORef Int)
  , gaIndexCursor :: !(IORef Int)
  , gaMaxVertices :: !Int
  , gaMaxIndices :: !Int
  }

vertexStrideBytes :: Int
vertexStrideBytes = 32

createGeometryArena :: VkContext -> Int -> Int -> IO GeometryArena
createGeometryArena ctx maxVerts maxIdxs = do
  let mv = max 1 maxVerts
      mi = max 1 maxIdxs
      vbSz = fromIntegral (mv * vertexStrideBytes) :: Vk.DeviceSize
      ibSz = fromIntegral (mi * 4) :: Vk.DeviceSize
  vb <-
    createBuffer
      ctx
      vbSz
      (Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT)
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  ib <-
    createBuffer
      ctx
      ibSz
      (Vk.BUFFER_USAGE_INDEX_BUFFER_BIT .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT)
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  vCur <- newIORef 0
  iCur <- newIORef 0
  pure (GeometryArena vb ib vCur iCur mv mi)

computeMeshAabb :: LoadedMeshData -> Aabb
computeMeshAabb m =
  case m.lmdVertices of
    [] -> Aabb (Vec3 (-0.5) (-0.5) (-0.5)) (Vec3 0.5 0.5 0.5)
    (v0 : vs) ->
      let p0 = v0.svPos
          (lo, hi) = foldl' (\(a, b) v -> (v3Min a v.svPos, v3Max b v.svPos)) (p0, p0) vs
       in Aabb lo hi

appendMeshToArena :: VkContext -> GeometryArena -> LoadedMeshData -> IO MeshArenaSlice
appendMeshToArena ctx arena mesh = do
  vCur <- readIORef arena.gaVertexCursor
  iCur <- readIORef arena.gaIndexCursor
  let vCount = length mesh.lmdVertices
      iCount = length mesh.lmdIndices
  if vCur + vCount > arena.gaMaxVertices || iCur + iCount > arena.gaMaxIndices
    then fail "GeometryArena capacity exceeded"
    else do
      let vbBytes = max 16 (fromIntegral (vCount * vertexStrideBytes) :: Vk.DeviceSize)
          ibBytes = max 16 (fromIntegral (iCount * 4) :: Vk.DeviceSize)
          hostProps = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
      vbStage <- createBuffer ctx vbBytes Vk.BUFFER_USAGE_TRANSFER_SRC_BIT hostProps
      ibStage <- createBuffer ctx ibBytes Vk.BUFFER_USAGE_TRANSFER_SRC_BIT hostProps
      pV <- Vk.mapMemory ctx.vcDevice vbStage.gbMemory 0 vbBytes zero
      pokeArray (castPtr pV) (VS.toList (VS.fromList mesh.lmdVertices))
      Vk.unmapMemory ctx.vcDevice vbStage.gbMemory
      pI <- Vk.mapMemory ctx.vcDevice ibStage.gbMemory 0 ibBytes zero
      pokeArray (castPtr pI) mesh.lmdIndices
      Vk.unmapMemory ctx.vcDevice ibStage.gbMemory
      let vbDstOff = fromIntegral (vCur * vertexStrideBytes) :: Vk.DeviceSize
          ibDstOff = fromIntegral (iCur * 4) :: Vk.DeviceSize
          vbCopy = Vk.BufferCopy 0 vbDstOff (fromIntegral (vCount * vertexStrideBytes))
          ibCopy = Vk.BufferCopy 0 ibDstOff (fromIntegral (iCount * 4))
      oneShotArena ctx $ \cmd -> do
        when (vCount > 0) $
          Vk.cmdCopyBuffer cmd vbStage.gbBuffer arena.gaVertexBuffer.gbBuffer (V.singleton vbCopy)
        when (iCount > 0) $
          Vk.cmdCopyBuffer cmd ibStage.gbBuffer arena.gaIndexBuffer.gbBuffer (V.singleton ibCopy)
      destroyBuffer ctx ibStage
      destroyBuffer ctx vbStage
      writeIORef arena.gaVertexCursor (vCur + vCount)
      writeIORef arena.gaIndexCursor (iCur + iCount)
      pure
        MeshArenaSlice
          { masVertexOffset = fromIntegral vCur
          , masFirstIndex = fromIntegral iCur
          , masIndexCount = fromIntegral iCount
          , masLocalAabb = computeMeshAabb mesh
          }

oneShotArena :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
oneShotArena ctx action = do
  let dev = ctx.vcDevice
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers dev alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  action cmd
  Vk.endCommandBuffer cmd
  fence <- Vk.createFence dev zero Nothing
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) fence
  _ <- Vk.waitForFences dev (V.singleton fence) True maxBound
  Vk.destroyFence dev fence Nothing
  Vk.freeCommandBuffers dev ctx.vcCommandPool cmds

destroyGeometryArena :: VkContext -> GeometryArena -> IO ()
destroyGeometryArena ctx arena = do
  destroyBuffer ctx arena.gaIndexBuffer
  destroyBuffer ctx arena.gaVertexBuffer

data MinZPushConstants = MinZPushConstants
  { mzSrcWidth :: !Word32
  , mzSrcHeight :: !Word32
  , mzDstWidth :: !Word32
  , mzDstHeight :: !Word32
  }
  deriving stock (Eq, Show)

instance Storable MinZPushConstants where
  sizeOf _ = 16
  alignment _ = 4
  peek p =
    MinZPushConstants
      <$> peekByteOff p 0
      <*> peekByteOff p 4
      <*> peekByteOff p 8
      <*> peekByteOff p 12
  poke p pc = do
    pokeByteOff p 0 pc.mzSrcWidth
    pokeByteOff p 4 pc.mzSrcHeight
    pokeByteOff p 8 pc.mzDstWidth
    pokeByteOff p 12 pc.mzDstHeight

data CullPushConstants = CullPushConstants
  { cpInstanceCount :: !Word32
  , cpHizWidth :: !Word32
  , cpHizHeight :: !Word32
  , cpNearPlane :: !Float
  , cpFrustumPlanes :: !(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
  }
  deriving stock (Eq, Show)

instance Storable CullPushConstants where
  sizeOf _ = 112
  alignment _ = 4
  peek p = do
    cnt <- peekByteOff p 0
    hw <- peekByteOff p 4
    hh <- peekByteOff p 8
    np <- peekByteOff p 12
    p0 <- peekByteOff p 16
    p1 <- peekByteOff p 32
    p2 <- peekByteOff p 48
    p3 <- peekByteOff p 64
    p4 <- peekByteOff p 80
    p5 <- peekByteOff p 96
    pure (CullPushConstants cnt hw hh np (p0, p1, p2, p3, p4, p5))
  poke p pc = do
    let (p0, p1, p2, p3, p4, p5) = pc.cpFrustumPlanes
    pokeByteOff p 0 pc.cpInstanceCount
    pokeByteOff p 4 pc.cpHizWidth
    pokeByteOff p 8 pc.cpHizHeight
    pokeByteOff p 12 pc.cpNearPlane
    pokeByteOff p 16 p0
    pokeByteOff p 32 p1
    pokeByteOff p 48 p2
    pokeByteOff p 64 p3
    pokeByteOff p 80 p4
    pokeByteOff p 96 p5

createComputePipe ::
  Vk.Device ->
  Vk.DescriptorSetLayout ->
  Word32 ->
  ByteString ->
  Text ->
  IO (Vk.PipelineLayout, Vk.Pipeline)
createComputePipe dev setLayout pushBytes spv entry = do
  let pushRange = Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 pushBytes
      plInfo :: Vk.PipelineLayoutCreateInfo
      plInfo =
        zero
          { Vk.setLayouts = V.singleton setLayout
          , Vk.pushConstantRanges = V.singleton pushRange
          }
  pl <- Vk.createPipelineLayout dev plInfo Nothing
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
  pure (pl, V.head pipes)
