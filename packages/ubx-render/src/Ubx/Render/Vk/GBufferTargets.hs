{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | 4-MRT `G-Buffer` targets, `DynamicRendering` pipeline, and AOV readback decoders (`Phase 7-B`).
module Ubx.Render.Vk.GBufferTargets
  ( GBufferTargets (..)
  , GBufferPipeline (..)
  , createGBufferTargets
  , destroyGBufferTargets
  , createGBufferPipe
  , createGBufferPipeWithAttrs
  , oneShotGb
  , readbackImageRaw
  , f16ToF32
  , decodeVelocityRg16fToRgba8
  , decodeR32fToRgba8
  )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word16, Word32, Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import GHC.Float (castWord32ToFloat)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data GBufferTargets = GBufferTargets
  { gbtWidth :: !Word32
  , gbtHeight :: !Word32
  , gbtRt0Albedo :: !GpuImage
  , gbtRt1Material :: !GpuImage
  , gbtRt2Normal :: !GpuImage
  , gbtRt3Velocity :: !GpuImage
  , gbtDepth :: !GpuImage
  }

data GBufferPipeline = GBufferPipeline
  { gbpLayout :: !Vk.PipelineLayout
  , gbpPipeline :: !Vk.Pipeline
  }

createGBufferTargets :: VkContext -> Word32 -> Word32 -> IO GBufferTargets
createGBufferTargets ctx w h = do
  let rtUsage =
        Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
      rtStUsage = rtUsage .|. Vk.IMAGE_USAGE_STORAGE_BIT
  rt0 <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM rtStUsage Vk.IMAGE_ASPECT_COLOR_BIT
  rt1 <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM rtStUsage Vk.IMAGE_ASPECT_COLOR_BIT
  rt2 <- createImage2D ctx w h Vk.FORMAT_R8G8B8A8_UNORM rtUsage Vk.IMAGE_ASPECT_COLOR_BIT
  rt3 <- createImage2D ctx w h Vk.FORMAT_R16G16_SFLOAT rtUsage Vk.IMAGE_ASPECT_COLOR_BIT
  depth <-
    createImage2D
      ctx
      w
      h
      Vk.FORMAT_D32_SFLOAT
      ( Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
      )
      Vk.IMAGE_ASPECT_DEPTH_BIT
  pure (GBufferTargets w h rt0 rt1 rt2 rt3 depth)

destroyGBufferTargets :: VkContext -> GBufferTargets -> IO ()
destroyGBufferTargets ctx t = do
  destroyImage ctx t.gbtDepth
  destroyImage ctx t.gbtRt3Velocity
  destroyImage ctx t.gbtRt2Normal
  destroyImage ctx t.gbtRt1Material
  destroyImage ctx t.gbtRt0Albedo

createGBufferPipe :: Vk.Device -> Vk.DescriptorSetLayout -> ShaderBinaryPair -> IO GBufferPipeline
createGBufferPipe dev bindlessDsl =
  createGBufferPipeWithAttrs
    dev
    bindlessDsl
    [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
    , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
    , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
    ]

createGBufferPipeWithAttrs ::
  Vk.Device ->
  Vk.DescriptorSetLayout ->
  [Vk.VertexInputAttributeDescription] ->
  ShaderBinaryPair ->
  IO GBufferPipeline
createGBufferPipeWithAttrs dev bindlessDsl attrList shaders = do
  let pushRange = Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 16
  pl <-
    Vk.createPipelineLayout
      dev
      (zero {Vk.setLayouts = V.singleton bindlessDsl, Vk.pushConstantRanges = V.singleton pushRange})
      Nothing
  vsMod <- Vk.createShaderModule dev (zero {Vk.code = shaders.sbpVertexSpirv}) Nothing
  fsMod <- Vk.createShaderModule dev (zero {Vk.code = shaders.sbpFragmentSpirv}) Nothing
  let vsStage :: Vk.PipelineShaderStageCreateInfo '[]
      vsStage =
        zero
          { Vk.stage = Vk.SHADER_STAGE_VERTEX_BIT
          , Vk.module' = vsMod
          , Vk.name = TE.encodeUtf8 shaders.sbpVertexEntry
          }
      fsStage :: Vk.PipelineShaderStageCreateInfo '[]
      fsStage =
        zero
          { Vk.stage = Vk.SHADER_STAGE_FRAGMENT_BIT
          , Vk.module' = fsMod
          , Vk.name = TE.encodeUtf8 shaders.sbpFragmentEntry
          }
      vBind = Vk.VertexInputBindingDescription 0 32 Vk.VERTEX_INPUT_RATE_VERTEX
      vAttrs = V.fromList attrList
      vertInput :: Vk.PipelineVertexInputStateCreateInfo '[]
      vertInput =
        zero
          { Vk.vertexBindingDescriptions = V.singleton vBind
          , Vk.vertexAttributeDescriptions = vAttrs
          }
      ia :: Vk.PipelineInputAssemblyStateCreateInfo
      ia = zero {Vk.topology = Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST}
      vpState :: Vk.PipelineViewportStateCreateInfo '[]
      vpState = zero {Vk.viewportCount = 1, Vk.scissorCount = 1}
      rast :: Vk.PipelineRasterizationStateCreateInfo '[]
      rast =
        zero
          { Vk.polygonMode = Vk.POLYGON_MODE_FILL
          , Vk.cullMode = Vk.CULL_MODE_BACK_BIT
          , Vk.frontFace = Vk.FRONT_FACE_CLOCKWISE
          , Vk.lineWidth = 1.0
          }
      ms :: Vk.PipelineMultisampleStateCreateInfo '[]
      ms = zero {Vk.rasterizationSamples = Vk.SAMPLE_COUNT_1_BIT}
      ds :: Vk.PipelineDepthStencilStateCreateInfo
      ds =
        zero
          { Vk.depthTestEnable = True
          , Vk.depthWriteEnable = True
          , Vk.depthCompareOp = Vk.COMPARE_OP_GREATER_OR_EQUAL
          }
      blendAtt =
        zero
          { Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          }
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.replicate 4 blendAtt}
      dyn :: Vk.PipelineDynamicStateCreateInfo
      dyn = zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]}
      colorFmts =
        V.fromList
          [ Vk.FORMAT_R8G8B8A8_UNORM
          , Vk.FORMAT_R8G8B8A8_UNORM
          , Vk.FORMAT_R8G8B8A8_UNORM
          , Vk.FORMAT_R16G16_SFLOAT
          ]
      rendering :: Vk13.PipelineRenderingCreateInfo
      rendering = zero {Vk13.colorAttachmentFormats = colorFmts, Vk13.depthAttachmentFormat = Vk.FORMAT_D32_SFLOAT}
      gpInfo :: Vk.GraphicsPipelineCreateInfo '[Vk13.PipelineRenderingCreateInfo]
      gpInfo =
        zero
          { Vk.stages = V.fromList [SomeStruct vsStage, SomeStruct fsStage]
          , Vk.vertexInputState = Just (SomeStruct vertInput)
          , Vk.inputAssemblyState = Just ia
          , Vk.viewportState = Just (SomeStruct vpState)
          , Vk.rasterizationState = Just (SomeStruct rast)
          , Vk.multisampleState = Just (SomeStruct ms)
          , Vk.depthStencilState = Just ds
          , Vk.colorBlendState = Just (SomeStruct cb)
          , Vk.dynamicState = Just dyn
          , Vk.layout = pl
          , Vk.renderPass = zero
          , Vk.subpass = 0
          }
          ::& rendering
            :& ()
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gpInfo)) Nothing
  Vk.destroyShaderModule dev vsMod Nothing
  Vk.destroyShaderModule dev fsMod Nothing
  pure (GBufferPipeline pl (V.head pipes))

oneShotGb :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
oneShotGb ctx action = do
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

readbackImageRaw :: VkContext -> GpuImage -> Vk.ImageLayout -> Word32 -> IO (VS.Vector Word8)
readbackImageRaw ctx img srcLayout bytesPerPx = do
  let w = img.giWidth
      h = img.giHeight
      sz = fromIntegral w * fromIntegral h * fromIntegral bytesPerPx :: Vk.DeviceSize
  buf <-
    createBuffer
      ctx
      sz
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  oneShotGb ctx $ \cmd -> do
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
      srcLayout
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
      Vk13.ACCESS_2_MEMORY_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_READ_BIT
    let reg =
          Vk.BufferImageCopy
            0
            0
            0
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D w h 1)
    Vk.cmdCopyImageToBuffer
      cmd
      img.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      buf.gbBuffer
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
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      srcLayout
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_READ_BIT
      Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
      (Vk13.ACCESS_2_MEMORY_READ_BIT .|. Vk13.ACCESS_2_MEMORY_WRITE_BIT)
  let numBytes = fromIntegral sz
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 sz zero
  mBuf <- VSM.new numBytes
  VSM.unsafeWith mBuf $ \dst -> copyBytes dst (castPtr ptr) numBytes
  out <- VS.unsafeFreeze mBuf
  Vk.unmapMemory ctx.vcDevice buf.gbMemory
  destroyBuffer ctx buf
  pure out

f16ToF32 :: Word16 -> Float
f16ToF32 h =
  let s = fromIntegral ((h `shiftR` 15) .&. 1) :: Word32
      e = fromIntegral ((h `shiftR` 10) .&. 0x1F) :: Int
      m = fromIntegral (h .&. 0x03FF) :: Word32
      bits
        | e == 0 && m == 0 = s `shiftL` 31
        | e == 0 =
            let norm :: Word32 -> Int -> (Word32, Int)
                norm mm ee
                  | (mm .&. 0x0400) /= 0 = (mm .&. 0x03FF, ee)
                  | otherwise = norm (mm `shiftL` 1) (ee - 1)
                (m', e') = norm m (-14)
             in (s `shiftL` 31) .|. (fromIntegral (e' + 127) `shiftL` 23) .|. (m' `shiftL` 13)
        | e == 31 = (s `shiftL` 31) .|. (0xFF `shiftL` 23) .|. (m `shiftL` 13)
        | otherwise = (s `shiftL` 31) .|. (fromIntegral (e - 15 + 127) `shiftL` 23) .|. (m `shiftL` 13)
   in castWord32ToFloat bits

readU16Le :: VS.Vector Word8 -> Int -> Word16
readU16Le v i =
  fromIntegral (v VS.! i) .|. (fromIntegral (v VS.! (i + 1)) `shiftL` 8)

readU32Le :: VS.Vector Word8 -> Int -> Word32
readU32Le v i =
  fromIntegral (v VS.! i)
    .|. (fromIntegral (v VS.! (i + 1)) `shiftL` 8)
    .|. (fromIntegral (v VS.! (i + 2)) `shiftL` 16)
    .|. (fromIntegral (v VS.! (i + 3)) `shiftL` 24)

clampU8 :: Float -> Word8
clampU8 x = floor (max 0.0 (min 255.0 x))

decodeVelocityRg16fToRgba8 :: VS.Vector Word8 -> (VS.Vector Word8, Int, Float)
decodeVelocityRg16fToRgba8 raw =
  let pxCount = VS.length raw `div` 4
      step (accNz, accMax) i =
        let vx = f16ToF32 (readU16Le raw (i * 4))
            vy = f16ToF32 (readU16Le raw (i * 4 + 2))
            mag = sqrt (vx * vx + vy * vy)
         in if mag > 1.0e-4 then (accNz + 1, max accMax mag) else (accNz, accMax)
      (nz, maxMag) = foldl' step (0 :: Int, 0.0 :: Float) [0 .. pxCount - 1]
      gen j =
        let i = j `div` 4
            c = j `mod` 4
            vx = f16ToF32 (readU16Le raw (i * 4))
            vy = f16ToF32 (readU16Le raw (i * 4 + 2))
            mag = sqrt (vx * vx + vy * vy)
         in case c of
              0 -> clampU8 (vx * 24.0 * 127.0 + 128.0)
              1 -> clampU8 (vy * 24.0 * 127.0 + 128.0)
              2 -> clampU8 (mag * 48.0 * 255.0)
              _ -> 255
   in (VS.generate (pxCount * 4) gen, nz, maxMag)

decodeR32fToRgba8 :: VS.Vector Word8 -> VS.Vector Word8
decodeR32fToRgba8 raw =
  let pxCount = VS.length raw `div` 4
      gen j =
        let i = j `div` 4
            c = j `mod` 4
         in if c == 3
              then 255
              else
                let z = max 0.0 (min 1.0 (castWord32ToFloat (readU32Le raw (i * 4))))
                 in clampU8 ((z ** 0.35) * 255.0)
   in VS.generate (pxCount * 4) gen
