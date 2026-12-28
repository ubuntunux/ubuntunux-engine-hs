{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Forward translucent graphics pipeline for `water_surface.slang` & `forward_stylized_fx.slang` (`Phase 7-D`).
module Ubx.Render.Vk.TranslucentPipe
  ( ForwardTranslucentPipe (..)
  , createForwardTranslucentPipe
  , destroyForwardTranslucentPipe
  )
where

import Data.Bits ((.|.))
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Ubx.Render.Types (ShaderBinaryPair (..))
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data ForwardTranslucentPipe = ForwardTranslucentPipe
  { ftpPipeLayout :: !Vk.PipelineLayout
  , ftpPipeline :: !Vk.Pipeline
  }

createForwardTranslucentPipe ::
  Vk.Device ->
  [Vk.DescriptorSetLayout] ->
  ShaderBinaryPair ->
  Bool ->
  IO ForwardTranslucentPipe
createForwardTranslucentPipe dev setLayouts shaders additive = do
  let pushRange =
        Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 16
  pl <-
    Vk.createPipelineLayout
      dev
      (zero {Vk.setLayouts = V.fromList setLayouts, Vk.pushConstantRanges = V.singleton pushRange})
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
        V.fromList
          [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
          , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
          , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
          ]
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
          , Vk.lineWidth = 1.0
          }
      ms :: Vk.PipelineMultisampleStateCreateInfo '[]
      ms = zero {Vk.rasterizationSamples = Vk.SAMPLE_COUNT_1_BIT}
      ds :: Vk.PipelineDepthStencilStateCreateInfo
      ds =
        zero
          { Vk.depthTestEnable = True
          , Vk.depthWriteEnable = False
          , Vk.depthCompareOp = Vk.COMPARE_OP_GREATER_OR_EQUAL
          }
      dstBlend = if additive then Vk.BLEND_FACTOR_ONE else Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
      blendAtt =
        zero
          { Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          , Vk.blendEnable = True
          , Vk.srcColorBlendFactor = Vk.BLEND_FACTOR_SRC_ALPHA
          , Vk.dstColorBlendFactor = dstBlend
          , Vk.colorBlendOp = Vk.BLEND_OP_ADD
          , Vk.srcAlphaBlendFactor = Vk.BLEND_FACTOR_ONE
          , Vk.dstAlphaBlendFactor = Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
          , Vk.alphaBlendOp = Vk.BLEND_OP_ADD
          }
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.singleton blendAtt}
      dyn :: Vk.PipelineDynamicStateCreateInfo
      dyn =
        zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]}
      rendering :: Vk13.PipelineRenderingCreateInfo
      rendering =
        zero
          { Vk13.colorAttachmentFormats = V.singleton Vk.FORMAT_R16G16B16A16_SFLOAT
          , Vk13.depthAttachmentFormat = Vk.FORMAT_D32_SFLOAT
          }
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
  pure (ForwardTranslucentPipe pl (V.head pipes))

destroyForwardTranslucentPipe :: Vk.Device -> ForwardTranslucentPipe -> IO ()
destroyForwardTranslucentPipe dev p = do
  Vk.destroyPipeline dev p.ftpPipeline Nothing
  Vk.destroyPipelineLayout dev p.ftpPipeLayout Nothing
