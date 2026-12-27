{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Standalone Vulkan 1.3 executor verifying the 4 optional generic engine passes
-- (`hiz_cull.comp`, `fft_ocean.comp`, `froxel_fog.comp`, `landscape_cdlod.slang`) with **VVL `0/0`**.
module Ubx.Render.Vk.GraphExecOpt
  ( OptionalPassReport (..)
  , verifyOptionalRenderPasses
  )
where

import Data.Aeson (ToJSON)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec4 (..))
import Ubx.Render.Shaders (loadComputeShader, loadGraphicsShaderPair)
import Ubx.Render.Types (ValidationCounters (..))
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2, readValidationCounters)
import Ubx.Render.Vk.GraphAssets (oneShotCmd)
import Ubx.Render.Vk.GraphOptLand (runLandscapeSmoke)
import Ubx.Render.Vk.Resources
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data OptionalPassReport = OptionalPassReport
  { oprHizVisibleCount :: !Word32
  , oprOceanDispatched :: !Bool
  , oprFroxelDispatched :: !Bool
  , oprLandscapeRendered :: !Bool
  , oprValidationErrors :: !Word32
  , oprValidationWarnings :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON OptionalPassReport

data HizCullPC = HizCullPC !Word32 !Word32 !Word32 !Float !Vec4 !Vec4 !Vec4 !Vec4 !Vec4 !Vec4

instance Storable HizCullPC where
  sizeOf _ = 112
  alignment _ = 4
  peek _ = fail "HizCullPC peek unused"
  poke ptr (HizCullPC cnt w h np p0 p1 p2 p3 p4 p5) = do
    pokeElemOff (castPtr ptr) 0 cnt
      >> pokeElemOff (castPtr ptr) 1 w
      >> pokeElemOff (castPtr ptr) 2 h
      >> pokeElemOff (castPtr ptr) 3 np
    pokeByteOff ptr 16 p0 >> pokeByteOff ptr 32 p1 >> pokeByteOff ptr 48 p2
    pokeByteOff ptr 64 p3 >> pokeByteOff ptr 80 p4 >> pokeByteOff ptr 96 p5

data OceanPC = OceanPC !Word32 !Float !Float !Float !Float !Float !Float !Float

instance Storable OceanPC where
  sizeOf _ = 32
  alignment _ = 4
  peek _ = fail "OceanPC peek unused"
  poke ptr (OceanPC g t ws ri dx dy ps ch) = do
    pokeElemOff (castPtr ptr) 0 g
      >> pokeElemOff (castPtr ptr) 1 t
      >> pokeElemOff (castPtr ptr) 2 ws
      >> pokeElemOff (castPtr ptr) 3 ri
    pokeElemOff (castPtr ptr) 4 dx
      >> pokeElemOff (castPtr ptr) 5 dy
      >> pokeElemOff (castPtr ptr) 6 ps
      >> pokeElemOff (castPtr ptr) 7 ch

data FroxelPC = FroxelPC !Word32 !Word32 !Word32 !Float !Vec4 !Vec4

instance Storable FroxelPC where
  sizeOf _ = 48
  alignment _ = 4
  peek _ = fail "FroxelPC peek unused"
  poke ptr (FroxelPC gx gy gz dens sun col) = do
    pokeElemOff (castPtr ptr) 0 gx
      >> pokeElemOff (castPtr ptr) 1 gy
      >> pokeElemOff (castPtr ptr) 2 gz
      >> pokeElemOff (castPtr ptr) 3 dens
    pokeByteOff ptr 16 sun >> pokeByteOff ptr 32 col

runHizCull :: VkContext -> (ByteString, Text) -> IO Word32
runHizCull ctx (spv, entry) = do
  let dev = ctx.vcDevice
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  instBuf <- createBuffer ctx 128 Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  pInst <- Vk.mapMemory dev instBuf.gbMemory 0 128 zero
  pokeArray
    (castPtr pInst :: Ptr Vec4)
    [ Vec4 0 0 10 2
    , Vec4 0.2 0.2 0.8 0.8
    , Vec4 2 0 12 2
    , Vec4 0.2 0.2 0.8 0.8
    , Vec4 (-2) 0 12 2
    , Vec4 0.2 0.2 0.8 0.8
    , Vec4 0 0 100 1
    , Vec4 0.2 0.2 0.8 0.8
    ]
  Vk.unmapMemory dev instBuf.gbMemory
  indBuf <- createBuffer ctx 80 Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  cntBuf <- createBuffer ctx 16 Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  pCnt <- Vk.mapMemory dev cntBuf.gbMemory 0 16 zero
  poke (castPtr pCnt :: Ptr Word32) 0
  Vk.unmapMemory dev cntBuf.gbMemory
  hizImg <-
    createImage2D
      ctx
      1
      1
      Vk.FORMAT_R32_SFLOAT
      (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  oneShotCmd ctx $ \cmd -> do
    cmdImageBarrier2
      cmd
      hizImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk.cmdClearColorImage
      cmd
      hizImg.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (Vk.Float32 0 0 0 0)
      (V.singleton (Vk.ImageSubresourceRange Vk.IMAGE_ASPECT_COLOR_BIT 0 1 0 1))
    cmdImageBarrier2
      cmd
      hizImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  samp <- Vk.createSampler dev zero Nothing
  let b i ty =
        zero
          { Vk.binding = i
          , Vk.descriptorType = ty
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
  dsl <-
    Vk.createDescriptorSetLayout
      dev
      ( zero
          { Vk.bindings =
              V.fromList
                [ b 0 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                , b 1 Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                , b 2 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                , b 3 Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                ]
          }
      )
      Nothing
  pool <-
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
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let ds = V.head sets
      mkBufW idx buf sz =
        SomeStruct
          ( zero
              { Vk.dstSet = ds
              , Vk.dstBinding = idx
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
              , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo buf.gbBuffer 0 sz)
              } ::
              Vk.WriteDescriptorSet '[]
          )
      imgW =
        SomeStruct
          ( zero
              { Vk.dstSet = ds
              , Vk.dstBinding = 1
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
              , Vk.imageInfo =
                  V.singleton (Vk.DescriptorImageInfo samp hizImg.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
              } ::
              Vk.WriteDescriptorSet '[]
          )
  Vk.updateDescriptorSets
    dev
    (V.fromList [mkBufW 0 instBuf 128, imgW, mkBufW 2 indBuf 80, mkBufW 3 cntBuf 16])
    V.empty
  pl <-
    Vk.createPipelineLayout
      dev
      ( zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges = V.singleton (Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 112)
          }
      )
      Nothing
  m <- Vk.createShaderModule dev (zero {Vk.code = spv}) Nothing
  let st :: Vk.PipelineShaderStageCreateInfo '[]
      st = zero {Vk.stage = Vk.SHADER_STAGE_COMPUTE_BIT, Vk.module' = m, Vk.name = TE.encodeUtf8 entry}
  (_, pipes) <-
    Vk.createComputePipelines
      dev
      zero
      ( V.singleton
          (SomeStruct (zero {Vk.stage = SomeStruct st, Vk.layout = pl} :: Vk.ComputePipelineCreateInfo '[]))
      )
      Nothing
  let pipe = V.head pipes
      pc =
        HizCullPC
          4
          1
          1
          0.1
          (Vec4 0 0 0 100)
          (Vec4 0 0 0 100)
          (Vec4 0 0 0 100)
          (Vec4 0 0 0 100)
          (Vec4 0 0 1 0)
          (Vec4 0 0 (-1) 500)
  oneShotCmd ctx $ \cmd -> do
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE pipe
    Vk.cmdBindDescriptorSets cmd Vk.PIPELINE_BIND_POINT_COMPUTE pl 0 (V.singleton ds) V.empty
    with pc $ \p -> Vk.cmdPushConstants cmd pl Vk.SHADER_STAGE_COMPUTE_BIT 0 112 (castPtr p)
    Vk.cmdDispatch cmd 1 1 1
  pOut <- Vk.mapMemory dev cntBuf.gbMemory 0 16 zero
  vis <- peek (castPtr pOut :: Ptr Word32)
  Vk.unmapMemory dev cntBuf.gbMemory
  Vk.destroyPipeline dev pipe Nothing
  Vk.destroyShaderModule dev m Nothing
  Vk.destroyPipelineLayout dev pl Nothing
  Vk.destroyDescriptorPool dev pool Nothing
  Vk.destroyDescriptorSetLayout dev dsl Nothing
  Vk.destroySampler dev samp Nothing
  destroyImage ctx hizImg
    >> destroyBuffer ctx cntBuf
    >> destroyBuffer ctx indBuf
    >> destroyBuffer ctx instBuf
  pure vis

runStorageImgComp ::
  Storable pc =>
  VkContext -> (ByteString, Text) -> GpuImage -> Word32 -> pc -> Word32 -> Word32 -> Word32 -> IO ()
runStorageImgComp ctx (spv, entry) img pcSize pc gx gy gz = do
  let dev = ctx.vcDevice
      b0 =
        zero
          { Vk.binding = 0
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.singleton b0}) Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes = V.singleton (Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 1)
          }
      )
      Nothing
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let ds = V.head sets
      w0 :: Vk.WriteDescriptorSet '[]
      w0 =
        zero
          { Vk.dstSet = ds
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo zero img.giView Vk.IMAGE_LAYOUT_GENERAL)
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct w0)) V.empty
  pl <-
    Vk.createPipelineLayout
      dev
      ( zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges = V.singleton (Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 pcSize)
          }
      )
      Nothing
  m <- Vk.createShaderModule dev (zero {Vk.code = spv}) Nothing
  let st :: Vk.PipelineShaderStageCreateInfo '[]
      st = zero {Vk.stage = Vk.SHADER_STAGE_COMPUTE_BIT, Vk.module' = m, Vk.name = TE.encodeUtf8 entry}
  (_, pipes) <-
    Vk.createComputePipelines
      dev
      zero
      ( V.singleton
          (SomeStruct (zero {Vk.stage = SomeStruct st, Vk.layout = pl} :: Vk.ComputePipelineCreateInfo '[]))
      )
      Nothing
  let pipe = V.head pipes
  oneShotCmd ctx $ \cmd -> do
    cmdImageBarrier2
      cmd
      img.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_WRITE_BIT
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE pipe
    Vk.cmdBindDescriptorSets cmd Vk.PIPELINE_BIND_POINT_COMPUTE pl 0 (V.singleton ds) V.empty
    with pc $ \p -> Vk.cmdPushConstants cmd pl Vk.SHADER_STAGE_COMPUTE_BIT 0 pcSize (castPtr p)
    Vk.cmdDispatch cmd gx gy gz
  Vk.destroyPipeline dev pipe Nothing
  Vk.destroyShaderModule dev m Nothing
  Vk.destroyPipelineLayout dev pl Nothing
  Vk.destroyDescriptorPool dev pool Nothing
  Vk.destroyDescriptorSetLayout dev dsl Nothing

verifyOptionalRenderPasses ::
  VkContext -> Maybe FilePath -> FilePath -> IO (Either Text OptionalPassReport)
verifyOptionalRenderPasses ctx mSpirv root = do
  eHiz <- loadComputeShader "hiz_cull" mSpirv root
  eOc <- loadComputeShader "fft_ocean" mSpirv root
  eFrx <- loadComputeShader "froxel_fog" mSpirv root
  eLnd <- loadGraphicsShaderPair "landscape_cdlod" mSpirv root
  case (eHiz, eOc, eFrx, eLnd) of
    (Right hizSh, Right ocSh, Right frxSh, Right lndSh) -> do
      vis <- runHizCull ctx hizSh
      ocImg <-
        createImage2D
          ctx
          64
          64
          Vk.FORMAT_R16G16B16A16_SFLOAT
          Vk.IMAGE_USAGE_STORAGE_BIT
          Vk.IMAGE_ASPECT_COLOR_BIT
      runStorageImgComp ctx ocSh ocImg 32 (OceanPC 64 1.0 8.0 0.35 1.0 0.25 32.0 0.8) 8 8 1
      destroyImage ctx ocImg
      frxImg <- createImage3D ctx 16 16 8 Vk.FORMAT_R16G16B16A16_SFLOAT Vk.IMAGE_USAGE_STORAGE_BIT
      runStorageImgComp
        ctx
        frxSh
        frxImg
        48
        (FroxelPC 16 16 8 0.04 (Vec4 0.4 0.7 0.5 0.5) (Vec4 0.8 0.75 0.65 1.0))
        2
        2
        8
      destroyImage ctx frxImg
      runLandscapeSmoke ctx lndSh
      ctrs <- readValidationCounters ctx
      pure (Right (OptionalPassReport vis True True True ctrs.vcErrors ctrs.vcWarnings))
    (Left e, _, _, _) -> pure (Left e)
    (_, Left e, _, _) -> pure (Left e)
    (_, _, Left e, _) -> pure (Left e)
    (_, _, _, Left e) -> pure (Left e)
