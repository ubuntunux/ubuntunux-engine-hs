{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

module Ubx.Render.Vk.Pipeline
  ( StaticPbrPipeline (..)
  , createStaticPbrPipeline
  , destroyStaticPbrPipeline
  )
where

import Data.Bits ((.|.))
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data StaticPbrPipeline = StaticPbrPipeline
  { sppDescSetLayout :: !Vk.DescriptorSetLayout
  , sppDescPool :: !Vk.DescriptorPool
  , sppDescSet :: !Vk.DescriptorSet
  , sppPipelineLayout :: !Vk.PipelineLayout
  , sppPipeline :: !Vk.Pipeline
  , sppSampler :: !Vk.Sampler
  }

createStaticPbrPipeline ::
  VkContext ->
  ShaderBinaryPair ->
  Vk.Format ->
  Vk.Format ->
  IO StaticPbrPipeline
createStaticPbrPipeline ctx shaders colorFmt depthFmt = do
  let dev = ctx.vcDevice
      b0 :: Vk.DescriptorSetLayoutBinding
      b0 =
        zero
          { Vk.binding = 0
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT
          }
      b1 :: Vk.DescriptorSetLayoutBinding
      b1 =
        zero
          { Vk.binding = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
          }
      dslInfo :: Vk.DescriptorSetLayoutCreateInfo '[]
      dslInfo = zero {Vk.bindings = V.fromList [b0, b1]}
  dsl <- Vk.createDescriptorSetLayout dev dslInfo Nothing

  let poolSizes =
        V.fromList
          [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 1
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 1
          ]
      poolInfo :: Vk.DescriptorPoolCreateInfo '[]
      poolInfo =
        zero
          { Vk.maxSets = 1
          , Vk.poolSizes = poolSizes
          }
  pool <- Vk.createDescriptorPool dev poolInfo Nothing
  let allocInfo :: Vk.DescriptorSetAllocateInfo '[]
      allocInfo = zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl}
  sets <- Vk.allocateDescriptorSets dev allocInfo
  let dset = V.head sets

      pushRange =
        Vk.PushConstantRange
          { Vk.stageFlags = Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT
          , Vk.offset = 0
          , Vk.size = 96
          }
      plInfo :: Vk.PipelineLayoutCreateInfo
      plInfo =
        zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges = V.singleton pushRange
          }
  pl <- Vk.createPipelineLayout dev plInfo Nothing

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
      blendAtt :: Vk.PipelineColorBlendAttachmentState
      blendAtt =
        zero
          { Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          }
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.singleton blendAtt}
      dyn :: Vk.PipelineDynamicStateCreateInfo
      dyn = zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]}
      rendering :: Vk13.PipelineRenderingCreateInfo
      rendering =
        zero
          { Vk13.colorAttachmentFormats = V.singleton colorFmt
          , Vk13.depthAttachmentFormat = depthFmt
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
  let pipe = V.head pipes
  Vk.destroyShaderModule dev vsMod Nothing
  Vk.destroyShaderModule dev fsMod Nothing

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
          , Vk.maxLod = 1.0
          }
      )
      Nothing
  pure (StaticPbrPipeline dsl pool dset pl pipe sampler)

destroyStaticPbrPipeline :: VkContext -> StaticPbrPipeline -> IO ()
destroyStaticPbrPipeline ctx p = do
  let dev = ctx.vcDevice
  Vk.destroySampler dev p.sppSampler Nothing
  Vk.destroyPipeline dev p.sppPipeline Nothing
  Vk.destroyPipelineLayout dev p.sppPipelineLayout Nothing
  Vk.destroyDescriptorPool dev p.sppDescPool Nothing
  Vk.destroyDescriptorSetLayout dev p.sppDescSetLayout Nothing
