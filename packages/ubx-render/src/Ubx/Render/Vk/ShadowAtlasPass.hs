{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | 4-Cascade CSM (`2x2`, `2048x2048`) + 4-Light DPSM (`4x2`, `2048x1024`) Shadow Depth Atlas pass.
module Ubx.Render.Vk.ShadowAtlasPass
  ( ShadowAtlasResources (..)
  , createShadowAtlasResources
  , recordShadowAtlasPasses
  , destroyShadowAtlasResources
  )
where

import Control.Monad (forM_, when)
import Data.Bits ((.|.))
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4, Vec4 (..), mat4Identity)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.UltraOptions (PointLightShadowMode (..), UltraRenderOptions (..))
import Ubx.Render.Vk.Arena (GeometryArena (..), MeshArenaSlice (..))
import Ubx.Render.Vk.Bindless (GlobalBindlessTable (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..), createImage2D, destroyImage)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data ShadowDepthPc = ShadowDepthPc
  { sdpLightVp :: !Mat4
  , sdpDpsmPosRad :: !Vec4
  , sdpModeAndHemi :: !Word32
  , sdpSkinnedFlag :: !Word32
  , sdpPad0 :: !Word32
  , sdpPad1 :: !Word32
  }

instance Storable ShadowDepthPc where
  sizeOf _ = 96
  alignment _ = 4
  peek p =
    ShadowDepthPc
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 80
      <*> peekByteOff p 84
      <*> peekByteOff p 88
      <*> peekByteOff p 92
  poke p u = do
    pokeByteOff p 0 u.sdpLightVp
    pokeByteOff p 64 u.sdpDpsmPosRad
    pokeByteOff p 80 u.sdpModeAndHemi
    pokeByteOff p 84 u.sdpSkinnedFlag
    pokeByteOff p 88 u.sdpPad0
    pokeByteOff p 92 u.sdpPad1

data ShadowAtlasResources = ShadowAtlasResources
  { sarCsmAtlas :: !GpuImage
  , sarDpsmAtlas :: !GpuImage
  , sarPipeLayout :: !Vk.PipelineLayout
  , sarPipeline :: !Vk.Pipeline
  , sarSampler :: !Vk.Sampler
  }

createShadowAtlasResources ::
  VkContext ->
  Vk.DescriptorSetLayout ->
  ShaderBinaryPair ->
  IO ShadowAtlasResources
createShadowAtlasResources ctx bindlessDsl shaders = do
  let dev = ctx.vcDevice
      dUsage =
        Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
  csmImg <- createImage2D ctx 2048 2048 Vk.FORMAT_D32_SFLOAT dUsage Vk.IMAGE_ASPECT_DEPTH_BIT
  dpsmImg <- createImage2D ctx 2048 1024 Vk.FORMAT_D32_SFLOAT dUsage Vk.IMAGE_ASPECT_DEPTH_BIT
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_NEAREST
          , Vk.minFilter = Vk.FILTER_NEAREST
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          }
      )
      Nothing
  let pushRange =
        Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 96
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
      vAttrs =
        V.singleton
          (Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0)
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
          , Vk.cullMode = Vk.CULL_MODE_NONE
          , Vk.frontFace = Vk.FRONT_FACE_CLOCKWISE
          , Vk.depthBiasEnable = True
          , Vk.depthBiasConstantFactor = -1.25
          , Vk.depthBiasSlopeFactor = -1.75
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
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.empty}
      dyn :: Vk.PipelineDynamicStateCreateInfo
      dyn =
        zero
          { Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]
          }
      rendInfo :: Vk13.PipelineRenderingCreateInfo
      rendInfo =
        zero
          { Vk13.colorAttachmentFormats = V.empty
          , Vk13.depthAttachmentFormat = Vk.FORMAT_D32_SFLOAT
          }
      gpInfo =
        ( zero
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
            } ::
            Vk.GraphicsPipelineCreateInfo '[]
        )
          ::& rendInfo
            :& ()
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gpInfo)) Nothing
  Vk.destroyShaderModule dev fsMod Nothing
  Vk.destroyShaderModule dev vsMod Nothing
  pure (ShadowAtlasResources csmImg dpsmImg pl (V.head pipes) sampler)

depthBarrier ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
depthBarrier cmd img =
  cmdImageBarrier2Ex
    cmd
    img
    Vk.IMAGE_ASPECT_DEPTH_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED

beginDepthAtlas :: Vk.CommandBuffer -> GpuImage -> IO ()
beginDepthAtlas cmd img = do
  depthBarrier
    cmd
    img.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
  let dAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = img.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      ext = Vk.Extent2D img.giWidth img.giHeight
  Vk13.cmdBeginRendering
    cmd
    ( zero
        { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
        , Vk13.layerCount = 1
        , Vk13.colorAttachments = V.empty
        , Vk13.depthAttachment = Just dAtt
        }
    )

endDepthAtlas :: Vk.CommandBuffer -> GpuImage -> IO ()
endDepthAtlas cmd img = do
  Vk13.cmdEndRendering cmd
  depthBarrier
    cmd
    img.giImage
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    (Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT .|. Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT)
    Vk13.ACCESS_2_SHADER_READ_BIT

drawCasterList ::
  Vk.CommandBuffer ->
  ShadowAtlasResources ->
  Mat4 ->
  Vec4 ->
  Word32 ->
  [(MeshArenaSlice, Word32, Bool)] ->
  IO ()
drawCasterList cmd res vp dpsm mode casters =
  forM_ casters $ \(sl, instIdx, isSkinned) -> do
    let pc = ShadowDepthPc vp dpsm mode (if isSkinned then 1 else 0) 0 0
    with pc $ \ptr ->
      Vk.cmdPushConstants
        cmd
        res.sarPipeLayout
        (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
        0
        96
        (castPtr ptr)
    Vk.cmdDrawIndexed cmd sl.masIndexCount 1 sl.masFirstIndex sl.masVertexOffset instIdx

recordShadowAtlasPasses ::
  Vk.CommandBuffer ->
  ShadowAtlasResources ->
  GeometryArena ->
  GlobalBindlessTable ->
  [(MeshArenaSlice, Word32, Bool)] ->
  [Mat4] ->
  [Vec4] ->
  UltraRenderOptions ->
  IO ()
recordShadowAtlasPasses cmd res arena bindless casters csmVps dpsmPosRads opts = do
  let bindCommon = do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS res.sarPipeline
        Vk.cmdBindDescriptorSets
          cmd
          Vk.PIPELINE_BIND_POINT_GRAPHICS
          res.sarPipeLayout
          0
          (V.singleton bindless.gbtDescSet)
          V.empty
        Vk.cmdBindVertexBuffers cmd 0 (V.singleton arena.gaVertexBuffer.gbBuffer) (V.singleton 0)
        Vk.cmdBindIndexBuffer cmd arena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32

  -- 1. 4-Cascade CSM Atlas (2x2 tiles of 1024x1024)
  beginDepthAtlas cmd res.sarCsmAtlas
  when (opts.uroCsmCascades > 0 && not (null csmVps)) $ do
    bindCommon
    forM_ (zip [0 :: Word32 ..] (take (fromIntegral opts.uroCsmCascades) csmVps)) $ \(ci, vp) -> do
      let tx = fromIntegral (ci `mod` 2) * 1024
          ty = fromIntegral (ci `div` 2) * 1024
      Vk.cmdSetViewport
        cmd
        0
        (V.singleton (Vk.Viewport (fromIntegral tx) (fromIntegral ty) 1024 1024 0 1))
      Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D tx ty) (Vk.Extent2D 1024 1024)))
      drawCasterList cmd res vp (Vec4 0 0 0 1) 0 casters
  endDepthAtlas cmd res.sarCsmAtlas

  -- 2. 4-Light DPSM Atlas (4x2 tiles of 512x512)
  beginDepthAtlas cmd res.sarDpsmAtlas
  when (opts.uroPointShadowMode == PointShadowDpsm && not (null dpsmPosRads)) $ do
    bindCommon
    forM_ (zip [0 :: Word32 ..] (take 4 dpsmPosRads)) $ \(li, posRad) ->
      forM_ [0 :: Int, 1] $ \hemi -> do
        let tx = fromIntegral li * 512
            ty = fromIntegral hemi * 512
            mode = if hemi == 0 then 1 else 2
        Vk.cmdSetViewport
          cmd
          0
          (V.singleton (Vk.Viewport (fromIntegral tx) (fromIntegral ty) 512 512 0 1))
        Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D tx ty) (Vk.Extent2D 512 512)))
        drawCasterList cmd res mat4Identity posRad mode casters
  endDepthAtlas cmd res.sarDpsmAtlas

destroyShadowAtlasResources :: VkContext -> ShadowAtlasResources -> IO ()
destroyShadowAtlasResources ctx res = do
  let dev = ctx.vcDevice
  Vk.destroyPipeline dev res.sarPipeline Nothing
  Vk.destroyPipelineLayout dev res.sarPipeLayout Nothing
  Vk.destroySampler dev res.sarSampler Nothing
  destroyImage ctx res.sarDpsmAtlas
  destroyImage ctx res.sarCsmAtlas
