{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | GPU Compute particles, `1.0x` native Korean HUD & 3D DebugWire, and `present_srgb`.
module Ubx.Render.Vk.ParticlesOverlayPass
  ( ParticlesOverlayResources (..)
  , createParticlesOverlayResources
  , recordParticlesComputeAndDraw
  , recordNative1xOverlay
  , recordPresentSrgb
  , resetParticlesBuffer
  , uploadCustomParticles
  , uploadRibbonVertices
  , destroyParticlesOverlayResources
  )
where

import Control.Monad (when)
import Data.Bits ((.|.))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Foreign.Storable (sizeOf)
import Ubx.Core.Math (Mat4, Vec2 (..), Vec3 (..), Vec4 (..))
import Ubx.Render.Font (buildTextFontAtlas)
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.UltraOptions (UltraRenderOptions (..))
import Ubx.Render.UltraShaders (UltraShaderBundle (..))
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , destroyComputeStage
  , dispatchComputeGroups
  , writeCsSsbo
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.FullGfxTypes
  ( DebugWireVertex (..)
  , FxVertex (..)
  , GpuParticle (..)
  , Sprite2dVertex (..)
  )
import Ubx.Render.Vk.OverlayHudPass (recordNative1xOverlay, recordPresentSrgb)
import Ubx.Render.Vk.ParticlesOverlayTypes
  ( ParticlesOverlayResources (..)
  , defaultSeedParticles
  , fw
  , hudH
  , hudW
  , maxParticles
  , maxRibbonVerts
  , maxWireVerts
  )
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.Transfer (cmdBufferBarrier2)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

mkGfxPipe ::
  Vk.Device ->
  [Vk.DescriptorSetLayout] ->
  Word32 ->
  Vk.ShaderStageFlags ->
  ShaderBinaryPair ->
  [Vk.VertexInputBindingDescription] ->
  [Vk.VertexInputAttributeDescription] ->
  Vk.PrimitiveTopology ->
  Vk.Format ->
  Maybe Vk.Format ->
  Bool ->
  Bool ->
  IO (Vk.PipelineLayout, Vk.Pipeline)
mkGfxPipe dev dsls pushB pushStages sp binds attrs topo colorFmt mDepthFmt blend addBlend = do
  let pRanges = if pushB > 0 then V.singleton (Vk.PushConstantRange pushStages 0 pushB) else V.empty
  pl <-
    Vk.createPipelineLayout
      dev
      (zero {Vk.setLayouts = V.fromList dsls, Vk.pushConstantRanges = pRanges})
      Nothing
  vsMod <- Vk.createShaderModule dev (zero {Vk.code = sp.sbpVertexSpirv}) Nothing
  fsMod <- Vk.createShaderModule dev (zero {Vk.code = sp.sbpFragmentSpirv}) Nothing
  let vsSt :: Vk.PipelineShaderStageCreateInfo '[]
      vsSt =
        zero
          { Vk.stage = Vk.SHADER_STAGE_VERTEX_BIT
          , Vk.module' = vsMod
          , Vk.name = TE.encodeUtf8 sp.sbpVertexEntry
          }
      fsSt :: Vk.PipelineShaderStageCreateInfo '[]
      fsSt =
        zero
          { Vk.stage = Vk.SHADER_STAGE_FRAGMENT_BIT
          , Vk.module' = fsMod
          , Vk.name = TE.encodeUtf8 sp.sbpFragmentEntry
          }
      vi :: Vk.PipelineVertexInputStateCreateInfo '[]
      vi =
        zero
          { Vk.vertexBindingDescriptions = V.fromList binds
          , Vk.vertexAttributeDescriptions = V.fromList attrs
          }
      allCols =
        Vk.COLOR_COMPONENT_R_BIT
          .|. Vk.COLOR_COMPONENT_G_BIT
          .|. Vk.COLOR_COMPONENT_B_BIT
          .|. Vk.COLOR_COMPONENT_A_BIT
      blAtt =
        if blend
          then
            zero
              { Vk.blendEnable = True
              , Vk.srcColorBlendFactor = Vk.BLEND_FACTOR_SRC_ALPHA
              , Vk.dstColorBlendFactor =
                  if addBlend then Vk.BLEND_FACTOR_ONE else Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
              , Vk.colorBlendOp = Vk.BLEND_OP_ADD
              , Vk.srcAlphaBlendFactor = Vk.BLEND_FACTOR_ONE
              , Vk.dstAlphaBlendFactor = Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
              , Vk.alphaBlendOp = Vk.BLEND_OP_ADD
              , Vk.colorWriteMask = allCols
              }
          else zero {Vk.colorWriteMask = allCols}
      ds = case mDepthFmt of
        Just _ ->
          zero
            { Vk.depthTestEnable = True
            , Vk.depthWriteEnable = False
            , Vk.depthCompareOp = Vk.COMPARE_OP_GREATER_OR_EQUAL
            }
        Nothing -> zero {Vk.depthTestEnable = False, Vk.depthWriteEnable = False}
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.singleton blAtt}
      ri :: Vk13.PipelineRenderingCreateInfo
      ri =
        zero
          { Vk13.colorAttachmentFormats = V.singleton colorFmt
          , Vk13.depthAttachmentFormat = fromMaybe Vk.FORMAT_UNDEFINED mDepthFmt
          }
      gp =
        ( zero
            { Vk.stages = V.fromList [SomeStruct vsSt, SomeStruct fsSt]
            , Vk.vertexInputState = Just (SomeStruct vi)
            , Vk.inputAssemblyState = Just (zero {Vk.topology = topo})
            , Vk.viewportState = Just (SomeStruct (zero {Vk.viewportCount = 1, Vk.scissorCount = 1}))
            , Vk.rasterizationState =
                Just
                  ( SomeStruct
                      (zero {Vk.polygonMode = Vk.POLYGON_MODE_FILL, Vk.cullMode = Vk.CULL_MODE_NONE, Vk.lineWidth = 1.0})
                  )
            , Vk.multisampleState = Just (SomeStruct (zero {Vk.rasterizationSamples = Vk.SAMPLE_COUNT_1_BIT}))
            , Vk.depthStencilState = Just ds
            , Vk.colorBlendState = Just (SomeStruct cb)
            , Vk.dynamicState =
                Just (zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]})
            , Vk.layout = pl
            } ::
            Vk.GraphicsPipelineCreateInfo '[]
        )
          ::& ri :& ()
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gp)) Nothing
  Vk.destroyShaderModule dev fsMod Nothing
  Vk.destroyShaderModule dev vsMod Nothing
  pure (pl, V.head pipes)

createParticlesOverlayResources ::
  VkContext ->
  Word32 ->
  Word32 ->
  Vk.Format ->
  Vk.ImageView ->
  UltraShaderBundle ->
  IO ParticlesOverlayResources
createParticlesOverlayResources ctx dispW dispH presentFmt ldrFinalView sh = do
  let dev = ctx.vcDevice
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 6
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 4
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 4
                ]
          }
      )
      Nothing
  let partBytes = fromIntegral (maxParticles * sizeOf (undefined :: GpuParticle))
      partVboBytes = fromIntegral (maxParticles * 6 * 48)
      ribVboBytes = fromIntegral (maxRibbonVerts * sizeOf (undefined :: FxVertex))
  pSsbo <- createBuffer ctx partBytes Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT hv
  pPtr <- Vk.mapMemory dev pSsbo.gbMemory 0 partBytes zero
  pokeArray (castPtr pPtr) defaultSeedParticles
  Vk.unmapMemory dev pSsbo.gbMemory
  pVbo <-
    createBuffer
      ctx
      partVboBytes
      (Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT .|. Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT)
      Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  rVbo <- createBuffer ctx ribVboBytes Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT hv
  rCountRef <- newIORef 0
  hudLinesRef <- newIORef []
  pSim <-
    createComputeStage
      dev
      pool
      [(0, Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER), (1, Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER)]
      64
      sh.usbParticleSim
      "main"
  writeCsSsbo dev pSim.csDescSet 0 pSsbo.gbBuffer
  writeCsSsbo dev pSim.csDescSet 1 pVbo.gbBuffer
  (fxPl, fxPipe) <-
    mkGfxPipe
      dev
      []
      64
      Vk.SHADER_STAGE_VERTEX_BIT
      sh.usbFxTranslucent
      [Vk.VertexInputBindingDescription 0 48 Vk.VERTEX_INPUT_RATE_VERTEX]
      [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32A32_SFLOAT 0
      , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32A32_SFLOAT 16
      , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32B32A32_SFLOAT 32
      ]
      Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST
      Vk.FORMAT_R16G16B16A16_SFLOAT
      (Just Vk.FORMAT_D32_SFLOAT)
      True
      True
  wireVbo <-
    createBuffer
      ctx
      (fromIntegral (maxWireVerts * sizeOf (undefined :: DebugWireVertex)))
      Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
      hv
  (wirePl, wirePipe) <-
    mkGfxPipe
      dev
      []
      64
      Vk.SHADER_STAGE_VERTEX_BIT
      sh.usbDebugWire
      [Vk.VertexInputBindingDescription 0 28 Vk.VERTEX_INPUT_RATE_VERTEX]
      [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
      , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32B32A32_SFLOAT 12
      ]
      Vk.PRIMITIVE_TOPOLOGY_LINE_LIST
      Vk.FORMAT_R8G8B8A8_UNORM
      Nothing
      True
      False
  hudImg <-
    createImage2D
      ctx
      hudW
      hudH
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  hudStg <- createBuffer ctx (fromIntegral (hudW * hudH * 4)) Vk.BUFFER_USAGE_TRANSFER_SRC_BIT hv
  hudVbo <-
    createBuffer
      ctx
      (fromIntegral (6 * sizeOf (undefined :: Sprite2dVertex)))
      Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT
      hv
  let x0 = -0.98 :: Float
      y0 = -0.98 :: Float
      x1 = x0 + (fromIntegral hudW / fromIntegral (max 1 dispW)) * 1.95
      y1 = y0 + (fromIntegral hudH / fromIntegral (max 1 dispH)) * 1.95
      quadVs =
        [ Sprite2dVertex (Vec3 x0 y0 0) (Vec2 0 0) (Vec4 1 1 1 1)
        , Sprite2dVertex (Vec3 x1 y0 0) (Vec2 1 0) (Vec4 1 1 1 1)
        , Sprite2dVertex (Vec3 x1 y1 0) (Vec2 1 1) (Vec4 1 1 1 1)
        , Sprite2dVertex (Vec3 x0 y0 0) (Vec2 0 0) (Vec4 1 1 1 1)
        , Sprite2dVertex (Vec3 x1 y1 0) (Vec2 1 1) (Vec4 1 1 1 1)
        , Sprite2dVertex (Vec3 x0 y1 0) (Vec2 0 1) (Vec4 1 1 1 1)
        ]
  hPtr <- Vk.mapMemory dev hudVbo.gbMemory 0 hudVbo.gbSize zero
  pokeArray (castPtr hPtr) quadVs
  Vk.unmapMemory dev hudVbo.gbMemory
  smp <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_LINEAR
          , Vk.minFilter = Vk.FILTER_LINEAR
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          }
      )
      Nothing
  let mkTexDsl =
        Vk.createDescriptorSetLayout
          dev
          ( zero
              { Vk.bindings =
                  V.singleton
                    ( zero
                        { Vk.binding = 0
                        , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                        , Vk.descriptorCount = 1
                        , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
                        }
                    )
              }
          )
          Nothing
      bindImg dset v =
        Vk.updateDescriptorSets
          dev
          ( V.singleton
              ( SomeStruct
                  ( zero
                      { Vk.dstSet = dset
                      , Vk.dstBinding = 0
                      , Vk.descriptorCount = 1
                      , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
                      , Vk.imageInfo = V.singleton (Vk.DescriptorImageInfo smp v Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
                      } ::
                      Vk.WriteDescriptorSet '[]
                  )
              )
          )
          V.empty
  hudDsl <- mkTexDsl
  hudSet <-
    V.head
      <$> Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton hudDsl})
  bindImg hudSet hudImg.giView
  (hudPl, hudPipe) <-
    mkGfxPipe
      dev
      [hudDsl]
      96
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      sh.usbSprite2d
      [Vk.VertexInputBindingDescription 0 36 Vk.VERTEX_INPUT_RATE_VERTEX]
      [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
      , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32_SFLOAT 12
      , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32B32A32_SFLOAT 20
      ]
      Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST
      Vk.FORMAT_R8G8B8A8_UNORM
      Nothing
      True
      False
  presDsl <- mkTexDsl
  presSet <-
    V.head
      <$> Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton presDsl})
  bindImg presSet ldrFinalView
  (presPl, presPipe) <-
    mkGfxPipe
      dev
      [presDsl]
      16
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      sh.usbPresentSrgb
      []
      []
      Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST
      presentFmt
      Nothing
      False
      False
  atlas <-
    buildTextFontAtlas
      16
      [ "StoneAge Ultra 렌더러 프리셋 | 다이노 랜서 V 쇼케이스"
      , "0123456789.:/|-+()[]%= abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_,"
      , "활성 옵션 구름 바다 커스틱스 안개 그림자 반사 블룸 광선 보케 모션블러"
      , "최상위 높음 중간 낮음 사용자 지정 필름 클린 외곽선 레트로 일시정지"
      , "시각화 대상 깊이 노멀 알베도 머티리얼 속도 아틀라스 최종 프레임"
      , "초합체! 미니어처 도시 · 씬 로더 전황 지도 바르가스"
      , "이동 모드 ~ 파티클 무기 리본 궤적 검증 오디오 비정점 & 샌드박스명중체력동기화타이란노티"
      , "다이노랜서티라노바르가스보스체력전황지도콘솔저장로드컷신발진도시방어초합체결정타카이저복선시청률결과차회예고완결필름클린자동스킵구역활성명중동기화기체출력피해모드오프닝셀빠른전투대기명령종료없음플래시"
      , "환경그래픽천체설정날씨오디오노출볼류메트릭구름대기안개카툰외곽선기본시간달위상일주기량바다활성화마스터볼륨효과음사운드토글창닫기열기식"
      , "게임메뉴계속하기플라이카메라모드종료드래그이동시점전환화살표마우스"
      ]
  pure $
    ParticlesOverlayResources
      pool
      (fromIntegral maxParticles)
      pSsbo
      pVbo
      rVbo
      rCountRef
      pSim
      fxPl
      fxPipe
      wireVbo
      wirePl
      wirePipe
      hudImg
      hudStg
      hudVbo
      hudDsl
      hudSet
      smp
      hudPl
      hudPipe
      atlas
      hudLinesRef
      presDsl
      presSet
      presPl
      presPipe
      presentFmt
      dispW
      dispH

recordParticlesComputeAndDraw ::
  Vk.CommandBuffer ->
  ParticlesOverlayResources ->
  Vk.ImageView ->
  Vk.ImageView ->
  Word32 ->
  Word32 ->
  Mat4 ->
  Vec3 ->
  Vec3 ->
  Float ->
  Float ->
  UltraRenderOptions ->
  IO ()
recordParticlesComputeAndDraw cmd res hdrView depthView iw ih vp right up dt timeSec opts =
  when opts.uroEnableGpuParticles $ do
    dispatchComputeGroups
      cmd
      res.porParticleSimStage
      [ fw right.v3x
      , fw right.v3y
      , fw right.v3z
      , 0
      , fw up.v3x
      , fw up.v3y
      , fw up.v3z
      , 0
      , fw dt
      , fw (-1.6)
      , fw 0.25
      , fw timeSec
      , res.porParticleCount
      , 0
      , 0
      , 0
      ]
      ((res.porParticleCount + 63) `div` 64)
      1
      1
    cmdBufferBarrier2
      cmd
      res.porParticleVbo.gbBuffer
      0
      res.porParticleVbo.gbSize
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_VERTEX_ATTRIBUTE_INPUT_BIT
      Vk13.ACCESS_2_VERTEX_ATTRIBUTE_READ_BIT
    let cAtt =
          SomeStruct
            ( zero
                { Vk13.imageView = hdrView
                , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
                , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                } ::
                Vk13.RenderingAttachmentInfo '[]
            )
        dAtt =
          SomeStruct
            ( zero
                { Vk13.imageView = depthView
                , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
                , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
                , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_NONE
                } ::
                Vk13.RenderingAttachmentInfo '[]
            )
        ext = Vk.Extent2D iw ih
    Vk13.cmdBeginRendering
      cmd
      ( zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton cAtt
          , Vk13.depthAttachment = Just dAtt
          }
      )
    Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral iw) (fromIntegral ih) 0 1))
    Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS res.porFxPipeline
    with vp $ \ptr -> Vk.cmdPushConstants cmd res.porFxPipeLayout Vk.SHADER_STAGE_VERTEX_BIT 0 64 (castPtr ptr)
    Vk.cmdBindVertexBuffers cmd 0 (V.singleton res.porParticleVbo.gbBuffer) (V.singleton 0)
    Vk.cmdDraw cmd (res.porParticleCount * 6) 1 0 0
    ribCount <- readIORef res.porRibbonVertCount
    when (ribCount > 0) $ do
      Vk.cmdBindVertexBuffers cmd 0 (V.singleton res.porRibbonVbo.gbBuffer) (V.singleton 0)
      Vk.cmdDraw cmd ribCount 1 0 0
    Vk13.cmdEndRendering cmd

resetParticlesBuffer :: VkContext -> ParticlesOverlayResources -> IO ()
resetParticlesBuffer ctx res = do
  uploadCustomParticles ctx res defaultSeedParticles
  writeIORef res.porRibbonVertCount 0
  writeIORef res.porLastHudLines []

uploadCustomParticles :: VkContext -> ParticlesOverlayResources -> [GpuParticle] -> IO ()
uploadCustomParticles ctx res custom = do
  let dev = ctx.vcDevice
      dead = GpuParticle (Vec4 0 0 0 0.01) (Vec4 0 0 0 0) (Vec4 0 0 0 0) (Vec4 0 0 0 0) (Vec4 0 0 0 0)
      padded = take maxParticles (custom <> repeat dead)
      partBytes = fromIntegral (maxParticles * sizeOf (undefined :: GpuParticle))
  pPtr <- Vk.mapMemory dev res.porParticleSsbo.gbMemory 0 partBytes zero
  pokeArray (castPtr pPtr) padded
  Vk.unmapMemory dev res.porParticleSsbo.gbMemory

uploadRibbonVertices :: VkContext -> ParticlesOverlayResources -> [FxVertex] -> IO ()
uploadRibbonVertices ctx res verts = do
  let capped = take maxRibbonVerts verts
      n = length capped
  when (n > 0) $ do
    let bytes = fromIntegral (n * sizeOf (undefined :: FxVertex))
    ptr <- Vk.mapMemory ctx.vcDevice res.porRibbonVbo.gbMemory 0 bytes zero
    pokeArray (castPtr ptr) capped
    Vk.unmapMemory ctx.vcDevice res.porRibbonVbo.gbMemory
  writeIORef res.porRibbonVertCount (fromIntegral n)

destroyParticlesOverlayResources :: VkContext -> ParticlesOverlayResources -> IO ()
destroyParticlesOverlayResources ctx res = do
  let dev = ctx.vcDevice
  mapM_
    (\p -> Vk.destroyPipeline dev p Nothing)
    [res.porPresentPipeline, res.porHudPipeline, res.porWirePipeline, res.porFxPipeline]
  mapM_
    (\p -> Vk.destroyPipelineLayout dev p Nothing)
    [res.porPresentPipeLayout, res.porHudPipeLayout, res.porWirePipeLayout, res.porFxPipeLayout]
  mapM_
    (\d -> Vk.destroyDescriptorSetLayout dev d Nothing)
    [res.porPresentSetLayout, res.porHudSetLayout]
  Vk.destroySampler dev res.porHudSampler Nothing
  destroyComputeStage dev res.porParticleSimStage
  Vk.destroyDescriptorPool dev res.porPool Nothing
  mapM_
    (destroyBuffer ctx)
    [ res.porHudVbo
    , res.porHudStaging
    , res.porWireVbo
    , res.porRibbonVbo
    , res.porParticleVbo
    , res.porParticleSsbo
    ]
  destroyImage ctx res.porHudImg
