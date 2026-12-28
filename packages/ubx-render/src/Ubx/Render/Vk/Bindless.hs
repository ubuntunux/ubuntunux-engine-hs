{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Global `Set 0` Bindless descriptor table + `InstanceData` / `MaterialData` / Bone SSBOs (`Phase 7-B`).
-- Every `Storable` struct matches `shaders/slang/common/bindless.slang` byte-for-byte.
module Ubx.Render.Vk.Bindless
  ( maxBindlessTextures
  , shadingDefaultLit
  , shadingSubsurfaceFace
  , shadingFoliage
  , shadingStylizedToon
  , shadingUnlit
  , GlobalFrameUniform (..)
  , InstanceDataGpu (..)
  , MaterialDataGpu (..)
  , defaultMaterialDataGpu
  , GBufferPushConstants (..)
  , GlobalBindlessTable (..)
  , createGlobalBindlessTable
  , registerBindlessTexture
  , uploadBindlessFrameData
  , destroyGlobalBindlessTable
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4 (..), Vec4 (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  , uploadBufferBytes
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core12 qualified as Vk12
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

maxBindlessTextures :: Word32
maxBindlessTextures = 1024

shadingDefaultLit, shadingSubsurfaceFace, shadingFoliage, shadingStylizedToon, shadingUnlit :: Float
shadingDefaultLit = 0.0
shadingSubsurfaceFace = 1.0
shadingFoliage = 2.0
shadingStylizedToon = 3.0
shadingUnlit = 4.0

-- | 272 bytes (`bindless.slang` `GlobalFrameUniform`).
data GlobalFrameUniform = GlobalFrameUniform
  { gfuViewProjCamRel :: !Mat4
  , gfuPrevViewProjCamRel :: !Mat4
  , gfuViewCamRel :: !Mat4
  , gfuSunDirIntensity :: !Vec4
  , gfuCameraWorldPosTime :: !Vec4
  , gfuJitterCurrPrev :: !Vec4
  , gfuWindDirStrength :: !Vec4
  , gfuScreenSizeInv :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable GlobalFrameUniform where
  sizeOf _ = 272
  alignment _ = 4
  peek p =
    GlobalFrameUniform
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 128
      <*> peekByteOff p 192
      <*> peekByteOff p 208
      <*> peekByteOff p 224
      <*> peekByteOff p 240
      <*> peekByteOff p 256
  poke p u = do
    pokeByteOff p 0 u.gfuViewProjCamRel
    pokeByteOff p 64 u.gfuPrevViewProjCamRel
    pokeByteOff p 128 u.gfuViewCamRel
    pokeByteOff p 192 u.gfuSunDirIntensity
    pokeByteOff p 208 u.gfuCameraWorldPosTime
    pokeByteOff p 224 u.gfuJitterCurrPrev
    pokeByteOff p 240 u.gfuWindDirStrength
    pokeByteOff p 256 u.gfuScreenSizeInv

-- | 176 bytes (`bindless.slang` `InstanceDataGpu`).
data InstanceDataGpu = InstanceDataGpu
  { idgCameraRelativeModel :: !Mat4
  , idgPrevCameraRelativeModel :: !Mat4
  , idgBoundsCenterRadius :: !Vec4
  , idgMeshMaterialSkin :: !(Word32, Word32, Word32, Word32)
  , idgDrawCmdTemplate :: !(Word32, Word32, Word32, Word32)
  }
  deriving stock (Eq, Show)

instance Storable InstanceDataGpu where
  sizeOf _ = 176
  alignment _ = 4
  peek p = do
    m0 <- peekByteOff p 0
    m1 <- peekByteOff p 64
    bcr <- peekByteOff p 128
    ms <- (,,,) <$> peekByteOff p 144 <*> peekByteOff p 148 <*> peekByteOff p 152 <*> peekByteOff p 156
    dc <- (,,,) <$> peekByteOff p 160 <*> peekByteOff p 164 <*> peekByteOff p 168 <*> peekByteOff p 172
    pure (InstanceDataGpu m0 m1 bcr ms dc)
  poke p i = do
    let (m0, m1, m2, m3) = i.idgMeshMaterialSkin
        (d0, d1, d2, d3) = i.idgDrawCmdTemplate
    pokeByteOff p 0 i.idgCameraRelativeModel
    pokeByteOff p 64 i.idgPrevCameraRelativeModel
    pokeByteOff p 128 i.idgBoundsCenterRadius
    pokeByteOff p 144 m0
    pokeByteOff p 148 m1
    pokeByteOff p 152 m2
    pokeByteOff p 156 m3
    pokeByteOff p 160 d0
    pokeByteOff p 164 d1
    pokeByteOff p 168 d2
    pokeByteOff p 172 d3

-- | 128 bytes (`bindless.slang` `MaterialDataGpu`).
data MaterialDataGpu = MaterialDataGpu
  { mdgBaseColorFactor :: !Vec4
  , mdgEmissiveFactorIntensity :: !Vec4
  , mdgPbrShading :: !Vec4
  , mdgTextures0 :: !(Word32, Word32, Word32, Word32)
  , mdgTextures1 :: !(Word32, Word32, Word32, Word32)
  , mdgSurfaceParams0 :: !Vec4
  , mdgSurfaceParams1 :: !Vec4
  , mdgExtraParams :: !Vec4
  }
  deriving stock (Eq, Show)

defaultMaterialDataGpu :: MaterialDataGpu
defaultMaterialDataGpu =
  MaterialDataGpu
    { mdgBaseColorFactor = Vec4 1.0 1.0 1.0 1.0
    , mdgEmissiveFactorIntensity = Vec4 0.0 0.0 0.0 0.0
    , mdgPbrShading = Vec4 0.55 0.05 1.0 shadingDefaultLit
    , mdgTextures0 = (0, 1, 2, 0)
    , mdgTextures1 = (0, 0, 0, 0)
    , mdgSurfaceParams0 = Vec4 1.0 0.0 0.25 0.0
    , mdgSurfaceParams1 = Vec4 0.0 0.0 1.0 1.0
    , mdgExtraParams = Vec4 0.0 0.0 0.0 0.0
    }

instance Storable MaterialDataGpu where
  sizeOf _ = 128
  alignment _ = 4
  peek p = do
    bc <- peekByteOff p 0
    em <- peekByteOff p 16
    ps <- peekByteOff p 32
    t0 <- (,,,) <$> peekByteOff p 48 <*> peekByteOff p 52 <*> peekByteOff p 56 <*> peekByteOff p 60
    t1 <- (,,,) <$> peekByteOff p 64 <*> peekByteOff p 68 <*> peekByteOff p 72 <*> peekByteOff p 76
    sp0 <- peekByteOff p 80
    sp1 <- peekByteOff p 96
    ex <- peekByteOff p 112
    pure (MaterialDataGpu bc em ps t0 t1 sp0 sp1 ex)
  poke p m = do
    let (a0, a1, a2, a3) = m.mdgTextures0
        (b0, b1, b2, b3) = m.mdgTextures1
    pokeByteOff p 0 m.mdgBaseColorFactor
    pokeByteOff p 16 m.mdgEmissiveFactorIntensity
    pokeByteOff p 32 m.mdgPbrShading
    pokeByteOff p 48 a0
    pokeByteOff p 52 a1
    pokeByteOff p 56 a2
    pokeByteOff p 60 a3
    pokeByteOff p 64 b0
    pokeByteOff p 68 b1
    pokeByteOff p 72 b2
    pokeByteOff p 76 b3
    pokeByteOff p 80 m.mdgSurfaceParams0
    pokeByteOff p 96 m.mdgSurfaceParams1
    pokeByteOff p 112 m.mdgExtraParams

-- | 16 bytes (`bindless.slang` `GBufferPushConstants`).
data GBufferPushConstants = GBufferPushConstants
  { gpcArchetypeFlags :: !Word32
  , gpcFrameIndex :: !Word32
  , gpcDitherOverride :: !Float
  , gpcPad :: !Float
  }
  deriving stock (Eq, Show)

instance Storable GBufferPushConstants where
  sizeOf _ = 16
  alignment _ = 4
  peek p =
    GBufferPushConstants
      <$> peekByteOff p 0
      <*> peekByteOff p 4
      <*> peekByteOff p 8
      <*> peekByteOff p 12
  poke p pc = do
    pokeByteOff p 0 pc.gpcArchetypeFlags
    pokeByteOff p 4 pc.gpcFrameIndex
    pokeByteOff p 8 pc.gpcDitherOverride
    pokeByteOff p 12 pc.gpcPad

data GlobalBindlessTable = GlobalBindlessTable
  { gbtSetLayout :: !Vk.DescriptorSetLayout
  , gbtDescPool :: !Vk.DescriptorPool
  , gbtDescSet :: !Vk.DescriptorSet
  , gbtSampler :: !Vk.Sampler
  , gbtFrameUbo :: !GpuBuffer
  , gbtInstanceSsbo :: !GpuBuffer
  , gbtMaterialSsbo :: !GpuBuffer
  , gbtCurrBonesSsbo :: !GpuBuffer
  , gbtPrevBonesSsbo :: !GpuBuffer
  , gbtTextures :: !(IORef [GpuImage])
  , gbtNextSlot :: !(IORef Word32)
  , gbtMaxInstances :: !Int
  , gbtMaxMaterials :: !Int
  , gbtMaxBones :: !Int
  }

createTex2dRgba8 :: VkContext -> Word32 -> Word32 -> ByteString -> IO GpuImage
createTex2dRgba8 ctx w h bytes = do
  img <-
    createImage2D
      ctx
      (max 1 w)
      (max 1 h)
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  let sz = fromIntegral (max 4 (BS.length bytes)) :: Vk.DeviceSize
  staging <-
    createBuffer
      ctx
      sz
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  uploadBufferBytes ctx staging bytes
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
  cmdImageBarrier2Ex
    cmd
    img.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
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
          (Vk.Extent3D (max 1 w) (max 1 h) 1)
  Vk.cmdCopyBufferToImage
    cmd
    staging.gbBuffer
    img.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    (V.singleton reg)
  cmdImageBarrier2Ex
    cmd
    img.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
  Vk.endCommandBuffer cmd
  fence <- Vk.createFence dev zero Nothing
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) fence
  _ <- Vk.waitForFences dev (V.singleton fence) True maxBound
  Vk.destroyFence dev fence Nothing
  Vk.freeCommandBuffers dev ctx.vcCommandPool cmds
  destroyBuffer ctx staging
  pure img

createGlobalBindlessTable :: VkContext -> Int -> Int -> Int -> IO GlobalBindlessTable
createGlobalBindlessTable ctx rawMaxInst rawMaxMat rawMaxBones = do
  let dev = ctx.vcDevice
      maxInst = max 1 rawMaxInst
      maxMat = max 1 rawMaxMat
      maxBones = max 1 rawMaxBones
      allGfx = Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT
      b bIdx bType bCnt bStage =
        zero
          { Vk.binding = bIdx
          , Vk.descriptorType = bType
          , Vk.descriptorCount = bCnt
          , Vk.stageFlags = bStage
          }
      bindings =
        V.fromList
          [ b 0 Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 1 allGfx
          , b 1 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 1 Vk.SHADER_STAGE_VERTEX_BIT
          , b 2 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 1 allGfx
          , b 3 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 1 Vk.SHADER_STAGE_VERTEX_BIT
          , b 4 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 1 Vk.SHADER_STAGE_VERTEX_BIT
          , b 5 Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER maxBindlessTextures Vk.SHADER_STAGE_FRAGMENT_BIT
          ]
      bFlags =
        V.fromList
          [ zero
          , zero
          , zero
          , zero
          , zero
          , Vk12.DESCRIPTOR_BINDING_PARTIALLY_BOUND_BIT .|. Vk12.DESCRIPTOR_BINDING_UPDATE_AFTER_BIND_BIT
          ]
      flagsInfo :: Vk12.DescriptorSetLayoutBindingFlagsCreateInfo
      flagsInfo = zero {Vk12.bindingFlags = bFlags}
      dslInfo :: Vk.DescriptorSetLayoutCreateInfo '[Vk12.DescriptorSetLayoutBindingFlagsCreateInfo]
      dslInfo =
        zero
          { Vk.flags = Vk.DESCRIPTOR_SET_LAYOUT_CREATE_UPDATE_AFTER_BIND_POOL_BIT
          , Vk.bindings = bindings
          }
          ::& flagsInfo
            :& ()
  dsl <- Vk.createDescriptorSetLayout dev dslInfo Nothing
  let poolSizes =
        V.fromList
          [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 1
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 4
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER maxBindlessTextures
          ]
      poolInfo :: Vk.DescriptorPoolCreateInfo '[]
      poolInfo =
        zero
          { Vk.flags = Vk.DESCRIPTOR_POOL_CREATE_UPDATE_AFTER_BIND_BIT
          , Vk.maxSets = 1
          , Vk.poolSizes = poolSizes
          }
  pool <- Vk.createDescriptorPool dev poolInfo Nothing
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let dset = V.head sets
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_LINEAR
          , Vk.minFilter = Vk.FILTER_LINEAR
          , Vk.mipmapMode = Vk.SAMPLER_MIPMAP_MODE_LINEAR
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_REPEAT
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_REPEAT
          , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_REPEAT
          , Vk.maxLod = 12.0
          }
      )
      Nothing
  let hostProps = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  frameUbo <- createBuffer ctx 272 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hostProps
  instSsbo <-
    createBuffer ctx (fromIntegral (maxInst * 176)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hostProps
  matSsbo <-
    createBuffer ctx (fromIntegral (maxMat * 128)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hostProps
  cBoneSsbo <-
    createBuffer ctx (fromIntegral (maxBones * 64)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hostProps
  pBoneSsbo <-
    createBuffer ctx (fromIntegral (maxBones * 64)) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hostProps
  fbWhite <- createTex2dRgba8 ctx 1 1 (BS.pack [255, 255, 255, 255])
  fbNorm <- createTex2dRgba8 ctx 1 1 (BS.pack [128, 128, 255, 255])
  fbOrm <- createTex2dRgba8 ctx 1 1 (BS.pack [255, 140, 0, 255])
  let wBuf bind bType buf sz =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = bind
          , Vk.descriptorCount = 1
          , Vk.descriptorType = bType
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo buf 0 sz)
          }
      wTex slot view =
        zero
          { Vk.dstSet = dset
          , Vk.dstBinding = 5
          , Vk.dstArrayElement = slot
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton (Vk.DescriptorImageInfo sampler view Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
      writes =
        V.fromList
          [ SomeStruct (wBuf 0 Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER frameUbo.gbBuffer 272)
          , SomeStruct (wBuf 1 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER instSsbo.gbBuffer instSsbo.gbSize)
          , SomeStruct (wBuf 2 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER matSsbo.gbBuffer matSsbo.gbSize)
          , SomeStruct (wBuf 3 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER cBoneSsbo.gbBuffer cBoneSsbo.gbSize)
          , SomeStruct (wBuf 4 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER pBoneSsbo.gbBuffer pBoneSsbo.gbSize)
          , SomeStruct (wTex 0 fbWhite.giView)
          , SomeStruct (wTex 1 fbNorm.giView)
          , SomeStruct (wTex 2 fbOrm.giView)
          ]
  Vk.updateDescriptorSets dev writes V.empty
  texRef <- newIORef [fbWhite, fbNorm, fbOrm]
  slotRef <- newIORef (3 :: Word32)
  pure
    GlobalBindlessTable
      { gbtSetLayout = dsl
      , gbtDescPool = pool
      , gbtDescSet = dset
      , gbtSampler = sampler
      , gbtFrameUbo = frameUbo
      , gbtInstanceSsbo = instSsbo
      , gbtMaterialSsbo = matSsbo
      , gbtCurrBonesSsbo = cBoneSsbo
      , gbtPrevBonesSsbo = pBoneSsbo
      , gbtTextures = texRef
      , gbtNextSlot = slotRef
      , gbtMaxInstances = maxInst
      , gbtMaxMaterials = maxMat
      , gbtMaxBones = maxBones
      }

registerBindlessTexture ::
  VkContext -> GlobalBindlessTable -> Word32 -> Word32 -> ByteString -> IO Word32
registerBindlessTexture ctx tbl w h rgba = do
  slot <- readIORef tbl.gbtNextSlot
  if slot >= maxBindlessTextures
    then fail "GlobalBindlessTable texture capacity exceeded"
    else do
      tex <- createTex2dRgba8 ctx w h rgba
      let wTex :: Vk.WriteDescriptorSet '[]
          wTex =
            zero
              { Vk.dstSet = tbl.gbtDescSet
              , Vk.dstBinding = 5
              , Vk.dstArrayElement = slot
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
              , Vk.imageInfo =
                  V.singleton
                    (Vk.DescriptorImageInfo tbl.gbtSampler tex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
              }
      Vk.updateDescriptorSets ctx.vcDevice (V.singleton (SomeStruct wTex)) V.empty
      prev <- readIORef tbl.gbtTextures
      writeIORef tbl.gbtTextures (tex : prev)
      writeIORef tbl.gbtNextSlot (slot + 1)
      pure slot

writeStorableList :: Storable a => VkContext -> GpuBuffer -> [a] -> Int -> IO ()
writeStorableList ctx buf xs maxCount =
  case take maxCount xs of
    [] -> pure ()
    ys -> do
      ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 buf.gbSize zero
      pokeArray (castPtr ptr) ys
      Vk.unmapMemory ctx.vcDevice buf.gbMemory

uploadBindlessFrameData ::
  VkContext ->
  GlobalBindlessTable ->
  GlobalFrameUniform ->
  [InstanceDataGpu] ->
  [MaterialDataGpu] ->
  [Mat4] ->
  [Mat4] ->
  IO ()
uploadBindlessFrameData ctx tbl frame insts mats cBones pBones = do
  writeStorableList ctx tbl.gbtFrameUbo [frame] 1
  writeStorableList ctx tbl.gbtInstanceSsbo insts tbl.gbtMaxInstances
  writeStorableList ctx tbl.gbtMaterialSsbo mats tbl.gbtMaxMaterials
  writeStorableList ctx tbl.gbtCurrBonesSsbo cBones tbl.gbtMaxBones
  writeStorableList ctx tbl.gbtPrevBonesSsbo pBones tbl.gbtMaxBones

destroyGlobalBindlessTable :: VkContext -> GlobalBindlessTable -> IO ()
destroyGlobalBindlessTable ctx tbl = do
  let dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  readIORef tbl.gbtTextures >>= mapM_ (destroyImage ctx)
  destroyBuffer ctx tbl.gbtPrevBonesSsbo
  destroyBuffer ctx tbl.gbtCurrBonesSsbo
  destroyBuffer ctx tbl.gbtMaterialSsbo
  destroyBuffer ctx tbl.gbtInstanceSsbo
  destroyBuffer ctx tbl.gbtFrameUbo
  Vk.destroySampler dev tbl.gbtSampler Nothing
  Vk.destroyDescriptorPool dev tbl.gbtDescPool Nothing
  Vk.destroyDescriptorSetLayout dev tbl.gbtSetLayout Nothing
