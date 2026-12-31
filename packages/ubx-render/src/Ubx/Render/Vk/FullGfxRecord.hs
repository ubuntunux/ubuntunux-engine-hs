{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Single-command-buffer 13-stage `StoneAge Ultra` frame graph recorder.
module Ubx.Render.Vk.FullGfxRecord
  ( recordFullGfxUltraFrame
  )
where

import Control.Monad (forM_, unless, when)
import Data.Bits ((.|.))
import Data.IORef (readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Ubx.Core.Math (Vec2 (..))
import Ubx.Render.Passes.ShadowCsm (TexelSnappedCsmCascades (..), buildTexelSnappedCsmCascades)
import Ubx.Render.UltraOptions (DebugAovTarget (..), UltraRenderOptions (..))
import Ubx.Render.UltraShowcase (ShowcaseDrawItem (..), ShowcaseFrameInputs (..))
import Ubx.Render.Vk.Arena (GeometryArena (..), MeshArenaSlice (..))
import Ubx.Render.Vk.Bindless (GBufferPushConstants (..), GlobalBindlessTable (..))
import Ubx.Render.Vk.ComputeStage (dispatchComputeGroups, dispatchComputeWords)
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.FullGfxHandles (FullGfxHandles (..))
import Ubx.Render.Vk.FullGfxRecordStages
  ( depthBarrier
  , fw
  , recordAovOverlayIntoLdr
  , recordAtmoAndTranslucent
  , recordDecalsAndMinZ
  , recordDeferredLightingUltra
  , recordFroxelFogUltra
  , recordGiAndClusterCull
  )
import Ubx.Render.Vk.FullGfxTypes (FullGfxOutput, GpuImageMipChain (..))
import Ubx.Render.Vk.FullGfxUniforms (extractDpsmLights, partitionShowcaseDraws, projectSunUv)
import Ubx.Render.Vk.GBufferTargets (GBufferPipeline (..), GBufferTargets (..))
import Ubx.Render.Vk.IblProbe (recordUpdateIbl)
import Ubx.Render.Vk.IfftOceanPass (recordIfftOceanSim)
import Ubx.Render.Vk.ParticlesOverlayPass
  ( recordNative1xOverlay
  , recordParticlesComputeAndDraw
  , recordPresentSrgb
  )
import Ubx.Render.Vk.ParticlesOverlayTypes (ParticlesOverlayResources (..))
import Ubx.Render.Vk.PostFxRecord (recordBuildSceneColorMips, recordPostFxUltraChain)
import Ubx.Render.Vk.PostFxSetup (PostFxResources (..), hdrMip0View)
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.ShadowAtlasPass (recordShadowAtlasPasses)
import Ubx.Render.Vk.Transfer (cmdBufferBarrier2)
import Ubx.Render.Vk.UiComponentPipe (recordUiComponents)
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..))
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core12 qualified as Vk12
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

stamp :: Vk.CommandBuffer -> Vk.QueryPool -> Word32 -> IO ()
stamp cmd = Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT

recordFullGfxUltraFrame ::
  Vk.CommandBuffer ->
  FullGfxHandles ->
  ShowcaseFrameInputs ->
  Bool ->
  FullGfxOutput ->
  IO ()
recordFullGfxUltraFrame cmd h fi lutsBaked output = do
  let opts = fi.sfiOptions
      csm = buildTexelSnappedCsmCascades fi.sfiSunDir fi.sfiCamWorldPos 0.2 140.0 0.72 1024
      dpsmPosRads = take 4 (extractDpsmLights fi)
      csmVps = take (fromIntegral opts.uroCsmCascades) csm.tsccCascadeMatrices
      sunUv = projectSunUv fi
      jitter = Vec2 (fst fi.sfiJitterCurr) (snd fi.sfiJitterCurr)
      (stdDraws, otherDraws) = partitionShowcaseDraws fi.sfiDraws
      orderedDraws = stdDraws <> otherDraws
      stdCount = fromIntegral (length stdDraws) :: Word32

  Vk.cmdResetQueryPool cmd h.fghQueryPool 0 16
  stamp cmd h.fghQueryPool 0

  -- 1. One-time LUT bake (BRDF + Bruneton Transmittance/Irradiance/Scattering/Multi-Scatter)
  unless lutsBaked (recordBakeUltraLuts cmd h)

  -- 2. Prev-frame Hi-Z 2-Pass Instance Cull
  histValid <- readIORef h.fghPostFx.pfrHistoryValid
  recordHiZCullUltra cmd h stdCount (lutsBaked && histValid && opts.uroEnableHiZCull)

  -- 3. 4-Cascade CSM (2x2) + 4-Light DPSM (4x2) Shadow Depth Atlas
  recordShadowAtlasPasses
    cmd
    h.fghShadows
    h.fghArena
    h.fghBindless
    (shadowCasters h orderedDraws)
    csmVps
    dpsmPosRads
    opts
  stamp cmd h.fghQueryPool 1

  -- 4. True 2D Butterfly IFFT Ocean Simulation (256x256)
  recordIfftOceanSim cmd h.fghOcean fi.sfiTimeSec opts

  -- 5. Dynamic Cubemap LightProbe IBL update (blend -> convolve -> prefilter)
  recordUpdateIbl h.fghIbl cmd fi.sfiSkyBlendRatio 0.35
  stamp cmd h.fghQueryPool 2

  -- 6. 4-MRT Bindless Indirect G-Buffer (Standard/Skinned/Triplanar/Landscape/Foliage/Face)
  recordGBufferAllArchetypes cmd h stdCount otherDraws fi.sfiFrameIndex

  -- 7. Deferred Decals (in-place RT0/RT1) -> Full Mipmapped Hi-Z Min-Z Pyramid
  recordDecalsAndMinZ cmd h fi
  stamp cmd h.fghQueryPool 3

  -- 8. GTAO (Bent Normal) + SSR + 1-Bounce SSGI + 3D Cluster Light Culling
  recordGiAndClusterCull cmd h fi

  -- 9. 3D Froxel Volumetric Fog (CSM + DPSM shafts + Temporal History)
  recordFroxelFogUltra cmd h

  -- 10. Linear-HDR Deferred Lighting Ultra (PCSS + Contact + DPSM + Clustered + Split-Sum IBL)
  recordDeferredLightingUltra cmd h
  stamp cmd h.fghQueryPool 4

  -- 11. Bruneton Multi-Scattering Sky/Clouds -> OpaqueCopy -> Ultra Ocean/Waterfall -> FX/Particles -> Mips
  recordAtmoAndTranslucent cmd h fi stdCount otherDraws
  recordParticlesComputeAndDraw
    cmd
    h.fghParticlesOverlay
    (hdrMip0View h.fghPostFx.pfrHdrInternal)
    h.fghGBuffer.gbtDepth.giView
    h.fghIntW
    h.fghIntH
    fi.sfiViewProjCamRel
    fi.sfiCamRight
    fi.sfiCamUp
    (1.0 / 60.0)
    fi.sfiTimeSec
    opts
  recordBuildSceneColorMips cmd h.fghPostFx
  depthBarrier
    cmd
    h.fghGBuffer.gbtDepth.giImage
    Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
  stamp cmd h.fghQueryPool 5

  -- 12. StoneAge Ultra Compute Post-FX Chain (AutoExp/GodRays/DoF/TAA/RCAS/Bloom/MotionBlur/AgX+LUT)
  recordPostFxUltraChain cmd h.fghPostFx sunUv jitter opts
  stamp cmd h.fghQueryPool 6

  -- 13. 1.0x Native Overlays (3D DebugWire + Componentized UI + Korean HUD + Live AOV Inspector) -> Present
  when (opts.uroDebugAov /= AovFinal) (recordAovOverlayIntoLdr cmd h opts.uroDebugAov)
  (uiQuads, uiLabels) <- readIORef h.fghUiPending
  recordUiComponents
    h.fghCtx
    cmd
    h.fghUiComp
    h.fghParticlesOverlay.porFontAtlas
    h.fghPostFx.pfrLdrFinal
    uiQuads
    uiLabels
  recordNative1xOverlay
    h.fghCtx
    cmd
    h.fghParticlesOverlay
    h.fghPostFx.pfrLdrFinal
    fi.sfiViewProjCamRel
    fi.sfiWireSegments
    fi.sfiHudLines
    opts
  recordPresentSrgb cmd h.fghParticlesOverlay h.fghPostFx.pfrLdrFinal output
  stamp cmd h.fghQueryPool 7

recordBakeUltraLuts :: Vk.CommandBuffer -> FullGfxHandles -> IO ()
recordBakeUltraLuts cmd h = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      bake2D img st pc w ht = do
        barrierColor2 cmd img Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
        dispatchComputeWords cmd st pc w ht
        barrierColor2 cmd img Vk.IMAGE_LAYOUT_GENERAL Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL rd comp
  bake2D h.fghBrdfLut.giImage h.fghBrdfStage [] 256 256
  bake2D
    h.fghAtmoTrans.giImage
    h.fghAtmoTransStage
    [ fw 5.8e-3
    , fw 13.5e-3
    , fw 33.1e-3
    , fw 8.0
    , fw 21.0e-3
    , fw 21.0e-3
    , fw 21.0e-3
    , fw 1.2
    , fw 0.65e-3
    , fw 6360.0
    , fw 6420.0
    , fw 18.0
    ]
    256
    64
  bake2D
    h.fghAtmoIrr.giImage
    h.fghAtmoIrrStage
    [fw 5.8e-3, fw 13.5e-3, fw 33.1e-3, fw 18.0, fw 21.0e-3, fw 21.0e-3, fw 21.0e-3, fw 0.1]
    64
    16
  barrierColor2 cmd h.fghAtmoScat.gi3Image Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  dispatchComputeGroups
    cmd
    h.fghAtmoScatStage
    [ fw 5.8e-3
    , fw 13.5e-3
    , fw 33.1e-3
    , fw 8.0
    , fw 21.0e-3
    , fw 21.0e-3
    , fw 21.0e-3
    , fw 1.2
    , fw 0.65e-3
    , fw 6360.0
    , fw 6420.0
    , fw 0.76
    ]
    8
    8
    8
  barrierColor2
    cmd
    h.fghAtmoScat.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  bake2D h.fghAtmoMulti.giImage h.fghAtmoMultiStage [] 32 32

recordHiZCullUltra :: Vk.CommandBuffer -> FullGfxHandles -> Word32 -> Bool -> IO ()
recordHiZCullUltra cmd h stdCount hizOn = do
  let tr = Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      drawInd = Vk13.PIPELINE_STAGE_2_DRAW_INDIRECT_BIT
  Vk.cmdFillBuffer cmd h.fghCountBuf.gbBuffer 0 4 0
  cmdBufferBarrier2
    cmd
    h.fghCountBuf.gbBuffer
    0
    4
    tr
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    comp
    (Vk13.ACCESS_2_SHADER_READ_BIT .|. Vk13.ACCESS_2_SHADER_WRITE_BIT)
  when (stdCount > 0) $
    dispatchComputeGroups
      cmd
      h.fghCullStage
      [ stdCount
      , h.fghHizPyramid.gimcWidth
      , h.fghHizPyramid.gimcHeight
      , h.fghHizPyramid.gimcMipLevels
      , fw 0.2
      , if hizOn then 1 else 0
      , 0
      , 0
      ]
      (divCeil stdCount 64)
      1
      1
  cmdBufferBarrier2
    cmd
    h.fghIndirectBuf.gbBuffer
    0
    h.fghIndirectBuf.gbSize
    comp
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    drawInd
    Vk13.ACCESS_2_INDIRECT_COMMAND_READ_BIT
  cmdBufferBarrier2
    cmd
    h.fghCountBuf.gbBuffer
    0
    4
    comp
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    (drawInd .|. tr)
    (Vk13.ACCESS_2_INDIRECT_COMMAND_READ_BIT .|. Vk13.ACCESS_2_TRANSFER_READ_BIT)
  Vk.cmdCopyBuffer
    cmd
    h.fghCountBuf.gbBuffer
    h.fghCountReadback.gbBuffer
    (V.singleton (Vk.BufferCopy 0 0 4))

recordGBufferAllArchetypes ::
  Vk.CommandBuffer -> FullGfxHandles -> Word32 -> [ShowcaseDrawItem] -> Word32 -> IO ()
recordGBufferAllArchetypes cmd h stdCount otherDraws frameIdx = do
  let t = h.fghGBuffer
      w = h.fghIntW
      ht = h.fghIntH
      ext = Vk.Extent2D w ht
      clr img =
        barrierColor2
          cmd
          img
          Vk.IMAGE_LAYOUT_UNDEFINED
          Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
          Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
          Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
  mapM_
    clr
    [t.gbtRt0Albedo.giImage, t.gbtRt1Material.giImage, t.gbtRt2Normal.giImage, t.gbtRt3Velocity.giImage]
  depthBarrier
    cmd
    t.gbtDepth.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
  let mkAtt v r g b a =
        SomeStruct
          ( zero
              { Vk13.imageView = v
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.Color (Vk.Float32 r g b a)
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      dAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = t.gbtDepth.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
  Vk13.cmdBeginRendering
    cmd
    ( zero
        { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
        , Vk13.layerCount = 1
        , Vk13.colorAttachments =
            V.fromList
              [ mkAtt t.gbtRt0Albedo.giView 0 0 0 0
              , mkAtt t.gbtRt1Material.giView 0.7 0 0.5 0.5
              , mkAtt t.gbtRt2Normal.giView 0.5 1 0.5 0
              , mkAtt t.gbtRt3Velocity.giView 0 0 0 0
              ]
        , Vk13.depthAttachment = Just dAtt
        }
    )
  Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral ht) 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton h.fghArena.gaVertexBuffer.gbBuffer) (V.singleton 0)
  Vk.cmdBindIndexBuffer cmd h.fghArena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
  let bindArch pipe archTag = do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe.gbpPipeline
        Vk.cmdBindDescriptorSets
          cmd
          Vk.PIPELINE_BIND_POINT_GRAPHICS
          pipe.gbpLayout
          0
          (V.singleton h.fghBindless.gbtDescSet)
          V.empty
        with (GBufferPushConstants archTag frameIdx 0.0 0.0) $ \ptr ->
          Vk.cmdPushConstants
            cmd
            pipe.gbpLayout
            (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
            0
            16
            (castPtr ptr)
  when (stdCount > 0) $ do
    bindArch h.fghGBufStandard 0
    Vk12.cmdDrawIndexedIndirectCount
      cmd
      h.fghIndirectBuf.gbBuffer
      0
      h.fghCountBuf.gbBuffer
      0
      stdCount
      20
  let indexedOthers = zip [stdCount ..] otherDraws
      drawBucket :: Text -> GBufferPipeline -> Word32 -> IO ()
      drawBucket key pipe tag = do
        let bs = [(idx, d) | (idx, d) <- indexedOthers, d.sdiArchetype == key]
        unless (null bs) $ do
          bindArch pipe tag
          forM_ bs $ \(idx, d) ->
            forM_ (Map.lookup d.sdiMesh h.fghMeshes) $ \sl ->
              Vk.cmdDrawIndexed cmd sl.masIndexCount 1 sl.masFirstIndex sl.masVertexOffset idx
  drawBucket "skinned" h.fghGBufSkinned 1
  drawBucket "triplanar" h.fghGBufTriplanar 2
  drawBucket "landscape" h.fghGBufLandscape 3
  drawBucket "foliage" h.fghGBufFoliage 4
  drawBucket "face" h.fghGBufFace 5
  Vk13.cmdEndRendering cmd

shadowCasters :: FullGfxHandles -> [ShowcaseDrawItem] -> [(MeshArenaSlice, Word32, Bool)]
shadowCasters h draws =
  [ (sl, idx, d.sdiSkinOffset > 0)
  | (idx, d) <- zip [0 :: Word32 ..] draws
  , d.sdiCastShadow
  , Just sl <- [Map.lookup d.sdiMesh h.fghMeshes]
  ]
