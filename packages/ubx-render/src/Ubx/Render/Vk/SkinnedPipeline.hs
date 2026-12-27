{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Real Vulkan 1.3 65-bone Skinned PBR pipeline consuming `skinned_pbr.slang` `.spv` (`Phase 7-G`).
-- Renders dual attachments (`SV_Target0` RGBA8 color + `SV_Target1` RG16F motion vectors) with **VVL `0/0`**.
module Ubx.Render.Vk.SkinnedPipeline
  ( SkinnedPoseReport (..)
  , renderSkinnedTwoPoses
  )
where

import Data.Aeson (ToJSON)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( Mat4 (..)
  , Quat (..)
  , Vec2 (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4FromTranslation
  , mat4Identity
  , mat4Mul
  , quatToMat4
  , v3ToD
  )
import Ubx.Core.Schema (CameraState (..), SkinnedMeshData (..), SkinnedVertexData (..))
import Ubx.Render.Capture (computeViewProjCamRel, encodeRgba8Png)
import Ubx.Render.LookDevPostFx (computeSsimRgba)
import Ubx.Render.Types (CameraUniformData (..), ShaderBinaryPair (..), ValidationCounters (..))
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2, readValidationCounters)
import Ubx.Render.Vk.GraphAssets (oneShotCmd, uploadRgbaTex)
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

data SkinnedPoseReport = SkinnedPoseReport
  { sprOk :: !Bool
  , sprVertexCount :: !Int
  , sprIndexCount :: !Int
  , sprPoseDiffSsim :: !Double
  , sprValidationErrors :: !Word32
  , sprValidationWarnings :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SkinnedPoseReport

data SkinnedVertGpu = SkinnedVertGpu !SkinnedVertexData

instance Storable SkinnedVertGpu where
  sizeOf _ = 64
  alignment _ = 4
  peek _ = fail "SkinnedVertGpu peek unused"
  poke ptr (SkinnedVertGpu v) = do
    let pf = castPtr ptr :: Ptr Float
        pu = castPtr ptr :: Ptr Word32
        (j0, j1, j2, j3) = v.skJoints
        (w0, w1, w2, w3) = v.skWeights
    pokeElemOff pf 0 v.skPosition.v3x
      >> pokeElemOff pf 1 v.skPosition.v3y
      >> pokeElemOff pf 2 v.skPosition.v3z
    pokeElemOff pf 3 v.skNormal.v3x
      >> pokeElemOff pf 4 v.skNormal.v3y
      >> pokeElemOff pf 5 v.skNormal.v3z
    pokeElemOff pf 6 v.skUv.v2x >> pokeElemOff pf 7 v.skUv.v2y
    pokeElemOff pu 8 j0 >> pokeElemOff pu 9 j1 >> pokeElemOff pu 10 j2 >> pokeElemOff pu 11 j3
    pokeElemOff pf 12 w0 >> pokeElemOff pf 13 w1 >> pokeElemOff pf 14 w2 >> pokeElemOff pf 15 w3

data SkinnedPC = SkinnedPC !Mat4 !Vec4 !Vec4 !Vec4

instance Storable SkinnedPC where
  sizeOf _ = 112
  alignment _ = 4
  peek _ = fail "SkinnedPC peek unused"
  poke ptr (SkinnedPC m col pbr lodE) = do
    poke (castPtr ptr) m
    pokeByteOff ptr 64 col
    pokeByteOff ptr 80 pbr
    pokeByteOff ptr 96 lodE

-- | Renders a rigged glTF mesh in 2 distinct 65-bone SSBO poses and returns PNGs + SSIM delta.
renderSkinnedTwoPoses ::
  VkContext ->
  ShaderBinaryPair ->
  SkinnedMeshData ->
  Word32 ->
  Word32 ->
  IO (ByteString, ByteString, SkinnedPoseReport)
renderSkinnedTwoPoses ctx sh mesh w h = do
  let dev = ctx.vcDevice
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
      verts = V.toList mesh.skmVertices
      idxs = V.toList mesh.skmIndices
  colorImg <-
    createImage2D
      ctx
      w
      h
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  motImg <-
    createImage2D
      ctx
      w
      h
      Vk.FORMAT_R16G16_SFLOAT
      Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
      Vk.IMAGE_ASPECT_COLOR_BIT
  depthImg <-
    createImage2D
      ctx
      w
      h
      Vk.FORMAT_D32_SFLOAT
      Vk.IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT
      Vk.IMAGE_ASPECT_DEPTH_BIT
  whiteTex <- uploadRgbaTex ctx 1 1 (VS.fromList [255, 255, 255, 255])
  vb <-
    createBuffer ctx (fromIntegral (max 64 (length verts * 64))) Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT hv
  pV <- Vk.mapMemory dev vb.gbMemory 0 vb.gbSize zero
  pokeArray (castPtr pV) (map SkinnedVertGpu verts)
  Vk.unmapMemory dev vb.gbMemory
  ib <- createBuffer ctx (fromIntegral (max 16 (length idxs * 4))) Vk.BUFFER_USAGE_INDEX_BUFFER_BIT hv
  pI <- Vk.mapMemory dev ib.gbMemory 0 ib.gbSize zero
  pokeArray (castPtr pI) idxs
  Vk.unmapMemory dev ib.gbMemory
  ubo <- createBuffer ctx 160 Vk.BUFFER_USAGE_UNIFORM_BUFFER_BIT hv
  let cam =
        CameraState
          (Vec3 0 1.2 (-4.0))
          (Vec3 0 0.9 0)
          (Vec3 0 1 0)
          45.0
          0.1
          50.0
          (Vec3 0.45 0.72 (-0.52))
          1.35
      (viewM, vpM) = computeViewProjCamRel cam w h
  pU <- Vk.mapMemory dev ubo.gbMemory 0 160 zero
  poke (castPtr pU) (CameraUniformData vpM viewM (Vec4 0.45 0.72 (-0.52) 1.35) (Vec4 0 1.2 (-4.0) 0))
  Vk.unmapMemory dev ubo.gbMemory
  boneBuf <- createBuffer ctx (65 * 64) Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  rb <- createBuffer ctx (fromIntegral w * fromIntegral h * 4) Vk.BUFFER_USAGE_TRANSFER_DST_BIT hv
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
      b2 =
        zero
          { Vk.binding = 2
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_VERTEX_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.fromList [b0, b1, b2]}) Nothing
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 1
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_UNIFORM_BUFFER 1
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 1
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 1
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
                    V.singleton (Vk.DescriptorImageInfo samp whiteTex.giView Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
                } ::
                Vk.WriteDescriptorSet '[]
            )
        , SomeStruct
            ( zero
                { Vk.dstSet = ds
                , Vk.dstBinding = 2
                , Vk.descriptorCount = 1
                , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
                , Vk.bufferInfo = V.singleton (Vk.DescriptorBufferInfo boneBuf.gbBuffer 0 (65 * 64))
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
              V.singleton (Vk.VertexInputBindingDescription 0 64 Vk.VERTEX_INPUT_RATE_VERTEX)
          , Vk.vertexAttributeDescriptions =
              V.fromList
                [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
                , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32_SFLOAT 12
                , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32_SFLOAT 24
                , Vk.VertexInputAttributeDescription 3 0 Vk.FORMAT_R32G32B32A32_UINT 32
                , Vk.VertexInputAttributeDescription 4 0 Vk.FORMAT_R32G32B32A32_SFLOAT 48
                ]
          }
      attAll =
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
          { Vk13.colorAttachmentFormats = V.fromList [Vk.FORMAT_R8G8B8A8_UNORM, Vk.FORMAT_R16G16_SFLOAT]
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
                    (zero {Vk.attachments = V.fromList [attAll, attAll]} :: Vk.PipelineColorBlendStateCreateInfo '[])
                )
          , Vk.dynamicState =
              Just (zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]})
          , Vk.layout = pl
          , Vk.next = (rend, ())
          }
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gp)) Nothing
  let pipe = V.head pipes
      camRel =
        mat4FromTranslation
          (Vec3 (-(cam.camPosition.v3x)) (-(cam.camPosition.v3y)) (-(cam.camPosition.v3z)))
      _ = v3ToD cam.camPosition
      pc = SkinnedPC camRel (Vec4 0.80 0.18 0.14 1.0) (Vec4 0.42 0.45 1.0 0.0) (Vec4 1.0 0.0 0.0 1.0)
      renderPose bones = do
        pB <- Vk.mapMemory dev boneBuf.gbMemory 0 (65 * 64) zero
        pokeArray (castPtr pB) (take 65 (bones <> repeat mat4Identity))
        Vk.unmapMemory dev boneBuf.gbMemory
        oneShotCmd ctx $ \cmd -> do
          cmdImageBarrier2
            cmd
            colorImg.giImage
            Vk.IMAGE_ASPECT_COLOR_BIT
            Vk.IMAGE_LAYOUT_UNDEFINED
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
            zero
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
          cmdImageBarrier2
            cmd
            motImg.giImage
            Vk.IMAGE_ASPECT_COLOR_BIT
            Vk.IMAGE_LAYOUT_UNDEFINED
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
            zero
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
          cmdImageBarrier2
            cmd
            depthImg.giImage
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
                  { Vk13.imageView = colorImg.giView
                  , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                  , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
                  , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                  , Vk13.clearValue = Vk.Color (Vk.Float32 0.16 0.22 0.30 1.0)
                  }
              mAtt :: Vk13.RenderingAttachmentInfo '[]
              mAtt =
                zero
                  { Vk13.imageView = motImg.giView
                  , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                  , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
                  , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                  , Vk13.clearValue = Vk.Color (Vk.Float32 0 0 0 0)
                  }
              dAtt :: Vk13.RenderingAttachmentInfo '[]
              dAtt =
                zero
                  { Vk13.imageView = depthImg.giView
                  , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
                  , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
                  , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_DONT_CARE
                  , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
                  }
          Vk13.cmdBeginRendering
            cmd
            ( zero
                { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)
                , Vk13.layerCount = 1
                , Vk13.colorAttachments = V.fromList [SomeStruct cAtt, SomeStruct mAtt]
                , Vk13.depthAttachment = Just (SomeStruct dAtt)
                } ::
                Vk13.RenderingInfo '[]
            )
          Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral h) 0 1))
          Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)))
          Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe
          Vk.cmdBindDescriptorSets cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pl 0 (V.singleton ds) V.empty
          Vk.cmdBindVertexBuffers cmd 0 (V.singleton vb.gbBuffer) (V.singleton 0)
          Vk.cmdBindIndexBuffer cmd ib.gbBuffer 0 Vk.INDEX_TYPE_UINT32
          with pc $ \p ->
            Vk.cmdPushConstants
              cmd
              pl
              (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
              0
              112
              (castPtr p)
          Vk.cmdDrawIndexed cmd (fromIntegral (length idxs)) 1 0 0 0
          Vk13.cmdEndRendering cmd
          cmdImageBarrier2
            cmd
            colorImg.giImage
            Vk.IMAGE_ASPECT_COLOR_BIT
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
            Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
            Vk13.ACCESS_2_TRANSFER_READ_BIT
          Vk.cmdCopyImageToBuffer
            cmd
            colorImg.giImage
            Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
            rb.gbBuffer
            ( V.singleton
                ( Vk.BufferImageCopy
                    0
                    0
                    0
                    (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                    (Vk.Offset3D 0 0 0)
                    (Vk.Extent3D w h 1)
                )
            )
        let nb = fromIntegral w * fromIntegral h * 4 :: Int
        pR <- Vk.mapMemory dev rb.gbMemory 0 (fromIntegral nb) zero
        mv <- VSM.new nb
        VSM.unsafeWith mv $ \dst -> copyBytes dst (castPtr pR :: Ptr Word8) nb
        Vk.unmapMemory dev rb.gbMemory
        VS.unsafeFreeze mv
      rotZ a = quatToMat4 (Quat (cos (a / 2)) 0 0 (sin (a / 2)))
      actionPose =
        [ mat4Identity
        , mat4FromTranslation (Vec3 0 0.08 0)
        , mat4Mul (mat4FromTranslation (Vec3 (-0.15) 0.55 0)) (rotZ 0.9)
        , mat4Mul (mat4FromTranslation (Vec3 0.15 0.65 0)) (rotZ (-1.1))
        ]
  imgA <- renderPose (replicate 4 mat4Identity)
  imgB <- renderPose actionPose
  ctrs <- readValidationCounters ctx
  Vk.destroyPipeline dev pipe Nothing
  Vk.destroyShaderModule dev fsM Nothing
  Vk.destroyShaderModule dev vsM Nothing
  Vk.destroyPipelineLayout dev pl Nothing
  Vk.destroyDescriptorPool dev pool Nothing
  Vk.destroyDescriptorSetLayout dev dsl Nothing
  Vk.destroySampler dev samp Nothing
  destroyBuffer ctx rb
    >> destroyBuffer ctx boneBuf
    >> destroyBuffer ctx ubo
    >> destroyBuffer ctx ib
    >> destroyBuffer ctx vb
  destroyImage ctx whiteTex
    >> destroyImage ctx depthImg
    >> destroyImage ctx motImg
    >> destroyImage ctx colorImg
  let ssim = computeSsimRgba w h imgA imgB
      ok = ssim < 0.995 && ctrs.vcErrors == 0 && ctrs.vcWarnings == 0
  pure
    ( encodeRgba8Png w h imgA
    , encodeRgba8Png w h imgB
    , SkinnedPoseReport ok (length verts) (length idxs) ssim ctrs.vcErrors ctrs.vcWarnings
    )
