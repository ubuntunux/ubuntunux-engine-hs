{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Pipeline constructors & lifecycle management for `Ubx.Render.Vk.GraphExec` (`Phase 7-C`).
module Ubx.Render.Vk.GraphPipes
  ( GraphExecutor (..)
  , createGraphExecutor
  , destroyGraphExecutor
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32)
import Ubx.Render.Font (FontAtlas)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.GraphAssets
  ( GlyphUvMap
  , buildPyroFlipbookAtlas
  , packFontAtlasSheet
  , uploadRgbaTex
  )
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
  )
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data GraphExecutor = GraphExecutor
  { geCtx :: !VkContext
  , geWidth :: !Word32
  , geHeight :: !Word32
  , geShadowSize :: !Word32
  , geHdrImg :: !GpuImage
  , geLdrImg :: !GpuImage
  , geDepthImg :: !GpuImage
  , geShadowImg :: !GpuImage
  , geReadback :: !GpuBuffer
  , geCamUbo :: !GpuBuffer
  , geWhiteTex :: !GpuImage
  , geFlipbookTex :: !GpuImage
  , geFontTex :: !GpuImage
  , geGlyphUvs :: !GlyphUvMap
  , geSpriteVb :: !GpuBuffer
  , gePbrPipe :: !StaticPbrPipeline
  , geDepthPipe :: !Vk.Pipeline
  , geSpriteLayout :: !Vk.PipelineLayout
  , geSpriteDsl :: !Vk.DescriptorSetLayout
  , geSpritePool :: !Vk.DescriptorPool
  , geSpriteFlipSet :: !Vk.DescriptorSet
  , geSpriteUiSet :: !Vk.DescriptorSet
  , geSpritePipe :: !Vk.Pipeline
  , geSpriteSampler :: !Vk.Sampler
  , gePostDsl :: !Vk.DescriptorSetLayout
  , gePostPool :: !Vk.DescriptorPool
  , gePostSet :: !Vk.DescriptorSet
  , gePostLayout :: !Vk.PipelineLayout
  , gePostPipe :: !Vk.Pipeline
  , geQueryPool :: !Vk.QueryPool
  }

createDepthOnlyPipe ::
  VkContext -> ShaderBinaryPair -> Vk.PipelineLayout -> Vk.Format -> IO Vk.Pipeline
createDepthOnlyPipe ctx sh pLayout depthFmt = do
  vsMod <- Vk.createShaderModule ctx.vcDevice (zero {Vk.code = sh.sbpVertexSpirv}) Nothing
  let vsSt :: Vk.PipelineShaderStageCreateInfo '[]
      vsSt =
        zero
          { Vk.stage = Vk.SHADER_STAGE_VERTEX_BIT
          , Vk.module' = vsMod
          , Vk.name = TE.encodeUtf8 sh.sbpVertexEntry
          }
      vi :: Vk.PipelineVertexInputStateCreateInfo '[]
      vi =
        zero
          { Vk.vertexBindingDescriptions =
              V.singleton (Vk.VertexInputBindingDescription 0 32 Vk.VERTEX_INPUT_RATE_VERTEX)
          , Vk.vertexAttributeDescriptions =
              V.fromList
                [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
                , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
                , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
                ]
          }
      vp :: Vk.PipelineViewportStateCreateInfo '[]
      vp = zero {Vk.viewportCount = 1, Vk.scissorCount = 1}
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
      rend :: Vk13.PipelineRenderingCreateInfo
      rend = zero {Vk13.depthAttachmentFormat = depthFmt}
      gp :: Vk.GraphicsPipelineCreateInfo '[Vk13.PipelineRenderingCreateInfo]
      gp =
        zero
          { Vk.stages = V.singleton (SomeStruct vsSt)
          , Vk.vertexInputState = Just (SomeStruct vi)
          , Vk.inputAssemblyState = Just (zero {Vk.topology = Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST})
          , Vk.viewportState = Just (SomeStruct vp)
          , Vk.rasterizationState = Just (SomeStruct rast)
          , Vk.multisampleState = Just (SomeStruct ms)
          , Vk.depthStencilState =
              Just
                ( zero
                    { Vk.depthTestEnable = True
                    , Vk.depthWriteEnable = True
                    , Vk.depthCompareOp = Vk.COMPARE_OP_GREATER_OR_EQUAL
                    }
                )
          , Vk.colorBlendState = Just (SomeStruct (zero :: Vk.PipelineColorBlendStateCreateInfo '[]))
          , Vk.dynamicState =
              Just (zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]})
          , Vk.layout = pLayout
          , Vk.next = (rend, ())
          }
  (_, pipes) <- Vk.createGraphicsPipelines ctx.vcDevice zero (V.singleton (SomeStruct gp)) Nothing
  Vk.destroyShaderModule ctx.vcDevice vsMod Nothing
  pure (V.head pipes)

createSpritePipe ::
  VkContext ->
  ShaderBinaryPair ->
  Vk.Format ->
  IO (Vk.DescriptorSetLayout, Vk.DescriptorPool, Vk.PipelineLayout, Vk.Pipeline, Vk.Sampler)
createSpritePipe ctx sh colorFmt = do
  let dev = ctx.vcDevice
      b0 =
        zero
          { Vk.binding = 0
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.singleton b0}) Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 2
          , Vk.poolSizes = V.singleton (Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 2)
          }
      )
      Nothing
  pl <-
    Vk.createPipelineLayout
      dev
      ( zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges =
              V.singleton
                (Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 96)
          }
      )
      Nothing
  vsM <- Vk.createShaderModule dev (zero {Vk.code = sh.sbpVertexSpirv}) Nothing
  fsM <- Vk.createShaderModule dev (zero {Vk.code = sh.sbpFragmentSpirv}) Nothing
  let vsSt :: Vk.PipelineShaderStageCreateInfo '[]
      vsSt =
        zero
          { Vk.stage = Vk.SHADER_STAGE_VERTEX_BIT
          , Vk.module' = vsM
          , Vk.name = TE.encodeUtf8 sh.sbpVertexEntry
          }
      fsSt :: Vk.PipelineShaderStageCreateInfo '[]
      fsSt =
        zero
          { Vk.stage = Vk.SHADER_STAGE_FRAGMENT_BIT
          , Vk.module' = fsM
          , Vk.name = TE.encodeUtf8 sh.sbpFragmentEntry
          }
      vi :: Vk.PipelineVertexInputStateCreateInfo '[]
      vi =
        zero
          { Vk.vertexBindingDescriptions =
              V.singleton (Vk.VertexInputBindingDescription 0 36 Vk.VERTEX_INPUT_RATE_VERTEX)
          , Vk.vertexAttributeDescriptions =
              V.fromList
                [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
                , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32_SFLOAT 12
                , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32B32A32_SFLOAT 20
                ]
          }
      vp :: Vk.PipelineViewportStateCreateInfo '[]
      vp = zero {Vk.viewportCount = 1, Vk.scissorCount = 1}
      rast :: Vk.PipelineRasterizationStateCreateInfo '[]
      rast = zero {Vk.polygonMode = Vk.POLYGON_MODE_FILL, Vk.cullMode = Vk.CULL_MODE_NONE, Vk.lineWidth = 1.0}
      ms :: Vk.PipelineMultisampleStateCreateInfo '[]
      ms = zero {Vk.rasterizationSamples = Vk.SAMPLE_COUNT_1_BIT}
      blendAtt =
        zero
          { Vk.blendEnable = True
          , Vk.srcColorBlendFactor = Vk.BLEND_FACTOR_SRC_ALPHA
          , Vk.dstColorBlendFactor = Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
          , Vk.colorBlendOp = Vk.BLEND_OP_ADD
          , Vk.srcAlphaBlendFactor = Vk.BLEND_FACTOR_ONE
          , Vk.dstAlphaBlendFactor = Vk.BLEND_FACTOR_ZERO
          , Vk.alphaBlendOp = Vk.BLEND_OP_ADD
          , Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          }
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.singleton blendAtt}
      rend :: Vk13.PipelineRenderingCreateInfo
      rend = zero {Vk13.colorAttachmentFormats = V.singleton colorFmt}
      gp :: Vk.GraphicsPipelineCreateInfo '[Vk13.PipelineRenderingCreateInfo]
      gp =
        zero
          { Vk.stages = V.fromList [SomeStruct vsSt, SomeStruct fsSt]
          , Vk.vertexInputState = Just (SomeStruct vi)
          , Vk.inputAssemblyState = Just (zero {Vk.topology = Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST})
          , Vk.viewportState = Just (SomeStruct vp)
          , Vk.rasterizationState = Just (SomeStruct rast)
          , Vk.multisampleState = Just (SomeStruct ms)
          , Vk.depthStencilState = Just (zero {Vk.depthTestEnable = False, Vk.depthWriteEnable = False})
          , Vk.colorBlendState = Just (SomeStruct cb)
          , Vk.dynamicState =
              Just (zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]})
          , Vk.layout = pl
          , Vk.next = (rend, ())
          }
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gp)) Nothing
  Vk.destroyShaderModule dev vsM Nothing
  Vk.destroyShaderModule dev fsM Nothing
  samp <-
    Vk.createSampler
      dev
      (zero {Vk.magFilter = Vk.FILTER_LINEAR, Vk.minFilter = Vk.FILTER_LINEAR})
      Nothing
  pure (dsl, pool, pl, V.head pipes, samp)

createPostFxCompPipe ::
  VkContext ->
  (ByteString, Text) ->
  IO (Vk.DescriptorSetLayout, Vk.DescriptorPool, Vk.DescriptorSet, Vk.PipelineLayout, Vk.Pipeline)
createPostFxCompPipe ctx (spv, entry) = do
  let dev = ctx.vcDevice
      mkB idx =
        zero
          { Vk.binding = idx
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.fromList [mkB 0, mkB 1]}) Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes = V.singleton (Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 2)
          }
      )
      Nothing
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  pl <-
    Vk.createPipelineLayout
      dev
      ( zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges = V.singleton (Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 48)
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
  Vk.destroyShaderModule dev m Nothing
  pure (dsl, pool, V.head sets, pl, V.head pipes)

createGraphExecutor ::
  VkContext ->
  Word32 ->
  Word32 ->
  ShaderBinaryPair ->
  ShaderBinaryPair ->
  (ByteString, Text) ->
  FontAtlas ->
  IO GraphExecutor
createGraphExecutor ctx w h pbrSh spriteSh postSh atlas = do
  let fmt = Vk.FORMAT_R8G8B8A8_UNORM
      dFmt = Vk.FORMAT_D32_SFLOAT
      u =
        Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_STORAGE_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  hdr <- createImage2D ctx w h fmt u Vk.IMAGE_ASPECT_COLOR_BIT
  ldr <- createImage2D ctx w h fmt u Vk.IMAGE_ASPECT_COLOR_BIT
  depth <-
    createImage2D ctx w h dFmt Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT Vk.IMAGE_ASPECT_DEPTH_BIT
  shadow <-
    createImage2D ctx 512 512 dFmt Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT Vk.IMAGE_ASPECT_DEPTH_BIT
  rb <- createBuffer ctx (fromIntegral w * fromIntegral h * 4) Vk.BUFFER_USAGE_TRANSFER_DST_BIT hv
  ubo <- createBuffer ctx 160 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  whiteTex <- uploadRgbaTex ctx 1 1 (VS.fromList [255, 255, 255, 255])
  let (fw, fh, fVec) = buildPyroFlipbookAtlas
  flipTex <- uploadRgbaTex ctx fw fh fVec
  (tw, th, tVec, uvMap) <- packFontAtlasSheet atlas
  fontTex <- uploadRgbaTex ctx tw th tVec
  spriteVb <- createBuffer ctx (4096 * 36) Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT hv
  pbrPipe <- createStaticPbrPipeline ctx pbrSh fmt dFmt
  let w0 :: Vk.WriteDescriptorSet '[]
      w0 =
        zero
          { Vk.dstSet = pbrPipe.sppDescSet
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo ubo.gbBuffer 0 160)
          }
      w1 :: Vk.WriteDescriptorSet '[]
      w1 =
        zero
          { Vk.dstSet = pbrPipe.sppDescSet
          , Vk.dstBinding = 1
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton
                (Vk.DescriptorImageInfo pbrPipe.sppSampler whiteTex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [SomeStruct w0, SomeStruct w1]) V.empty
  depthPipe <- createDepthOnlyPipe ctx pbrSh pbrPipe.sppPipelineLayout dFmt
  (sDsl, sPool, sPl, sPipe, sSamp) <- createSpritePipe ctx spriteSh fmt
  sSets <-
    Vk.allocateDescriptorSets
      ctx.vcDevice
      (zero {Vk.descriptorPool = sPool, Vk.setLayouts = V.fromList [sDsl, sDsl]})
  let (sFlip, sUi) = (sSets V.! 0, sSets V.! 1)
      bTex ds img =
        SomeStruct
          ( zero
              { Vk.dstSet = ds
              , Vk.dstBinding = 0
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
              , Vk.imageInfo =
                  V.singleton (Vk.DescriptorImageInfo sSamp img.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
              } ::
              Vk.WriteDescriptorSet '[]
          )
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [bTex sFlip flipTex, bTex sUi fontTex]) V.empty
  (pDsl, pPool, pSet, pPl, pPipe) <- createPostFxCompPipe ctx postSh
  let bSt b img =
        SomeStruct
          ( zero
              { Vk.dstSet = pSet
              , Vk.dstBinding = b
              , Vk.descriptorCount = 1
              , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
              , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo zero img.giView Vk.IMAGE_LAYOUT_GENERAL)
              } ::
              Vk.WriteDescriptorSet '[]
          )
  Vk.updateDescriptorSets ctx.vcDevice (V.fromList [bSt 0 hdr, bSt 1 ldr]) V.empty
  qp <-
    Vk.createQueryPool
      ctx.vcDevice
      (zero {Vk.queryType = Vk.QUERY_TYPE_TIMESTAMP, Vk.queryCount = 2})
      Nothing
  pure
    ( GraphExecutor
        ctx
        w
        h
        512
        hdr
        ldr
        depth
        shadow
        rb
        ubo
        whiteTex
        flipTex
        fontTex
        uvMap
        spriteVb
        pbrPipe
        depthPipe
        sPl
        sDsl
        sPool
        sFlip
        sUi
        sPipe
        sSamp
        pDsl
        pPool
        pSet
        pPl
        pPipe
        qp
    )

destroyGraphExecutor :: GraphExecutor -> IO ()
destroyGraphExecutor ge = do
  let dev = ge.geCtx.vcDevice
  Vk.destroyQueryPool dev ge.geQueryPool Nothing
  Vk.destroyPipeline dev ge.gePostPipe Nothing
  Vk.destroyPipelineLayout dev ge.gePostLayout Nothing
  Vk.destroyDescriptorPool dev ge.gePostPool Nothing
  Vk.destroyDescriptorSetLayout dev ge.gePostDsl Nothing
  Vk.destroySampler dev ge.geSpriteSampler Nothing
  Vk.destroyPipeline dev ge.geSpritePipe Nothing
  Vk.destroyPipelineLayout dev ge.geSpriteLayout Nothing
  Vk.destroyDescriptorPool dev ge.geSpritePool Nothing
  Vk.destroyDescriptorSetLayout dev ge.geSpriteDsl Nothing
  Vk.destroyPipeline dev ge.geDepthPipe Nothing
  destroyStaticPbrPipeline ge.geCtx ge.gePbrPipe
  destroyBuffer ge.geCtx ge.geSpriteVb
  destroyImage ge.geCtx ge.geFontTex
  destroyImage ge.geCtx ge.geFlipbookTex
  destroyImage ge.geCtx ge.geWhiteTex
  destroyBuffer ge.geCtx ge.geCamUbo
  destroyBuffer ge.geCtx ge.geReadback
  destroyImage ge.geCtx ge.geShadowImg
  destroyImage ge.geCtx ge.geDepthImg
  destroyImage ge.geCtx ge.geLdrImg
  destroyImage ge.geCtx ge.geHdrImg
