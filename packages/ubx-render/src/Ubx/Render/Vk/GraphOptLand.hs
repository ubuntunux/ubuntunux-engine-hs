{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Standalone Vulkan 1.3 `landscape_cdlod.slang` smoke pass (`Phase 7-C`).
module Ubx.Render.Vk.GraphOptLand
  ( runLandscapeSmoke
  )
where

import Data.Bits ((.|.))
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4, Vec4 (..), mat4Identity)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2)
import Ubx.Render.Vk.GraphAssets (oneShotCmd)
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

data LandPC = LandPC !Mat4 !Vec4 !Vec4 !Vec4

instance Storable LandPC where
  sizeOf _ = 112
  alignment _ = 4
  peek _ = fail "LandPC peek unused"
  poke ptr (LandPC m tp gc rc) = do
    poke (castPtr ptr) m
    pokeByteOff ptr 64 tp
    pokeByteOff ptr 80 gc
    pokeByteOff ptr 96 rc

data LandVert = LandVert !Float !Float !Float !Float !Float !Float !Float !Float !Float

instance Storable LandVert where
  sizeOf _ = 36
  alignment _ = 4
  peek _ = fail "LandVert peek unused"
  poke ptr (LandVert x y z nx ny nz u v md) = do
    let p = castPtr ptr :: Ptr Float
    pokeElemOff p 0 x >> pokeElemOff p 1 y >> pokeElemOff p 2 z
    pokeElemOff p 3 nx >> pokeElemOff p 4 ny >> pokeElemOff p 5 nz
    pokeElemOff p 6 u >> pokeElemOff p 7 v >> pokeElemOff p 8 md

runLandscapeSmoke :: VkContext -> ShaderBinaryPair -> IO ()
runLandscapeSmoke ctx sh = do
  let dev = ctx.vcDevice
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  cImg <-
    createImage2D
      ctx
      64
      64
      Vk.FORMAT_R8G8B8A8_UNORM
      Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
      Vk.IMAGE_ASPECT_COLOR_BIT
  dImg <-
    createImage2D
      ctx
      64
      64
      Vk.FORMAT_D32_SFLOAT
      Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
      Vk.IMAGE_ASPECT_DEPTH_BIT
  holeImg <-
    createImage2D ctx 1 1 Vk.FORMAT_R8G8B8A8_UNORM Vk.IMAGE_USAGE_SAMPLED_BIT Vk.IMAGE_ASPECT_COLOR_BIT
  oneShotCmd ctx $ \cmd ->
    cmdImageBarrier2
      cmd
      holeImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  ubo <- createBuffer ctx 160 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  vb <- createBuffer ctx (36 * 3) Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT hv
  pVb <- Vk.mapMemory dev vb.gbMemory 0 (36 * 3) zero
  pokeArray
    (castPtr pVb :: Ptr LandVert)
    [LandVert (-1) 0 1 0 1 0 0 0 0, LandVert 1 0 1 0 1 0 1 0 0, LandVert 0 0 3 0 1 0 0.5 1 0]
  Vk.unmapMemory dev vb.gbMemory
  samp <- Vk.createSampler dev zero Nothing
  let b0 =
        zero
          { Vk.binding = 0
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT
          }
      b1 =
        zero
          { Vk.binding = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.fromList [b0, b1]}) Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 1
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 1
                ]
          }
      )
      Nothing
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let ds = V.head sets
      ws =
        [ SomeStruct
            ( zero
                { Vk.dstSet = ds
                , Vk.dstBinding = 0
                , Vk.descriptorCount = 1
                , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
                , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo ubo.gbBuffer 0 160)
                } ::
                Vk.WriteDescriptorSet '[]
            )
        , SomeStruct
            ( zero
                { Vk.dstSet = ds
                , Vk.dstBinding = 1
                , Vk.descriptorCount = 1
                , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                , Vk.imageInfo =
                    V.singleton (Vk.DescriptorImageInfo samp holeImg.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
                } ::
                Vk.WriteDescriptorSet '[]
            )
        ]
  Vk.updateDescriptorSets dev (V.fromList ws) V.empty
  pl <-
    Vk.createPipelineLayout
      dev
      ( zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges =
              V.singleton
                (Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 112)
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
                , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
                , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
                , Vk.VertexInputAttributeDescription 3 0 Vk.FORMAT_R32_SFLOAT 32
                ]
          }
      blendAtt =
        zero
          { Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          }
      rend :: Vk13.PipelineRenderingCreateInfo
      rend =
        zero
          { Vk13.colorAttachmentFormats = V.singleton Vk.FORMAT_R8G8B8A8_UNORM
          , Vk13.depthAttachmentFormat = Vk.FORMAT_D32_SFLOAT
          }
      gp :: Vk.GraphicsPipelineCreateInfo '[Vk13.PipelineRenderingCreateInfo]
      gp =
        zero
          { Vk.stages = V.fromList [SomeStruct vsSt, SomeStruct fsSt]
          , Vk.vertexInputState = Just (SomeStruct vi)
          , Vk.inputAssemblyState = Just (zero {Vk.topology = Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST})
          , Vk.viewportState =
              Just
                ( SomeStruct
                    (zero {Vk.viewportCount = 1, Vk.scissorCount = 1} :: Vk.PipelineViewportStateCreateInfo '[])
                )
          , Vk.rasterizationState =
              Just
                ( SomeStruct
                    ( zero {Vk.polygonMode = Vk.POLYGON_MODE_FILL, Vk.cullMode = Vk.CULL_MODE_NONE, Vk.lineWidth = 1.0} ::
                        Vk.PipelineRasterizationStateCreateInfo '[]
                    )
                )
          , Vk.multisampleState =
              Just
                ( SomeStruct
                    (zero {Vk.rasterizationSamples = Vk.SAMPLE_COUNT_1_BIT} :: Vk.PipelineMultisampleStateCreateInfo '[])
                )
          , Vk.depthStencilState =
              Just
                ( zero
                    { Vk.depthTestEnable = True
                    , Vk.depthWriteEnable = True
                    , Vk.depthCompareOp = Vk.COMPARE_OP_GREATER_OR_EQUAL
                    }
                )
          , Vk.colorBlendState =
              Just
                ( SomeStruct
                    (zero {Vk.attachments = V.singleton blendAtt} :: Vk.PipelineColorBlendStateCreateInfo '[])
                )
          , Vk.dynamicState =
              Just (zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]})
          , Vk.layout = pl
          , Vk.next = (rend, ())
          }
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gp)) Nothing
  let pipe = V.head pipes
      lpc = LandPC mat4Identity (Vec4 0.5 1.0 0.25 0.5) (Vec4 0.35 0.45 0.25 1.0) (Vec4 0.42 0.40 0.38 1.0)
  oneShotCmd ctx $ \cmd -> do
    cmdImageBarrier2
      cmd
      cImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    cmdImageBarrier2
      cmd
      dImg.giImage
      Vk.IMAGE_ASPECT_DEPTH_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
      Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    let cAtt :: Vk13.RenderingAttachmentInfo '[]
        cAtt =
          zero
            { Vk13.imageView = cImg.giView
            , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
            , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
            , Vk13.clearValue = Vk.Color (Vk.Float32 0 0 0 1)
            }
        dAtt :: Vk13.RenderingAttachmentInfo '[]
        dAtt =
          zero
            { Vk13.imageView = dImg.giView
            , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
            , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
            , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_DONT_CARE
            , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
            }
    Vk13.cmdBeginRendering
      cmd
      ( zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D 64 64)
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton (SomeStruct cAtt)
          , Vk13.depthAttachment = Just (SomeStruct dAtt)
          } ::
          Vk13.RenderingInfo '[]
      )
    Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 64 64 0 1))
    Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D 64 64)))
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe
    Vk.cmdBindDescriptorSets cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pl 0 (V.singleton ds) V.empty
    Vk.cmdBindVertexBuffers cmd 0 (V.singleton vb.gbBuffer) (V.singleton 0)
    with lpc $ \p ->
      Vk.cmdPushConstants
        cmd
        pl
        (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
        0
        112
        (castPtr p)
    Vk.cmdDraw cmd 3 1 0 0
    Vk13.cmdEndRendering cmd
  Vk.destroyPipeline dev pipe Nothing
  Vk.destroyShaderModule dev fsM Nothing
  Vk.destroyShaderModule dev vsM Nothing
  Vk.destroyPipelineLayout dev pl Nothing
  Vk.destroyDescriptorPool dev pool Nothing
  Vk.destroyDescriptorSetLayout dev dsl Nothing
  Vk.destroySampler dev samp Nothing
  destroyBuffer ctx vb
  destroyBuffer ctx ubo
  destroyImage ctx holeImg
  destroyImage ctx dImg
  destroyImage ctx cImg
