{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Mid- and late-frame command-buffer recording stages for the `StoneAge Ultra` graph.
module Ubx.Render.Vk.FullGfxRecordStages
  ( fw
  , depthBarrier
  , mipBarrier
  , recordDecalsAndMinZ
  , recordGiAndClusterCull
  , recordFroxelFogUltra
  , recordDeferredLightingUltra
  , recordAtmoAndTranslucent
  , recordAovOverlayIntoLdr
  )
where

import Control.Monad (forM_, unless)
import Data.Bits ((.|.))
import Data.Map.Strict qualified as Map
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import GHC.Float (castFloatToWord32)
import Ubx.Render.Passes.AovInspector
  ( AovInspectConfig (..)
  , AovViewType (..)
  , defaultAovInspectConfig
  )
import Ubx.Render.UltraOptions (DebugAovTarget (..), UltraRenderOptions (..))
import Ubx.Render.UltraShowcase (ShowcaseDrawItem (..), ShowcaseFrameInputs (..))
import Ubx.Render.Vk.AovPass (recordAovLiveView)
import Ubx.Render.Vk.Arena (GeometryArena (..), MeshArenaSlice (..))
import Ubx.Render.Vk.Bindless (GBufferPushConstants (..), GlobalBindlessTable (..))
import Ubx.Render.Vk.CelestialAssets (defaultCelestialEnvPc)
import Ubx.Render.Vk.ComputeStage (ComputeStage (..), dispatchComputeGroups, dispatchComputeWords)
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.FullGfxHandles (FullGfxHandles (..))
import Ubx.Render.Vk.FullGfxTypes (GpuImageMipChain (..))
import Ubx.Render.Vk.GBufferTargets (GBufferTargets (..))
import Ubx.Render.Vk.IfftOceanPass (IfftOceanResources (..))
import Ubx.Render.Vk.PostFxRecord (recordCopyHdrOpaque)
import Ubx.Render.Vk.PostFxSetup (PostFxResources (..), hdrMip0View)
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.ShadowAtlasPass (ShadowAtlasResources (..))
import Ubx.Render.Vk.Transfer (cmdBufferBarrier2, cmdImageBarrier2Ex)
import Ubx.Render.Vk.TranslucentPipe (ForwardTranslucentPipe (..))
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..))
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

fw :: Float -> Word32
fw = castFloatToWord32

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

mipBarrier ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Word32 ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
mipBarrier cmd img lvl =
  cmdImageBarrier2Ex
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    lvl
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED

recordDecalsAndMinZ :: Vk.CommandBuffer -> FullGfxHandles -> ShowcaseFrameInputs -> IO ()
recordDecalsAndMinZ cmd h fi = do
  let t = h.fghGBuffer
      comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      wf = fromIntegral h.fghIntW :: Float
      hf = fromIntegral h.fghIntH :: Float
  depthBarrier
    cmd
    t.gbtDepth.giImage
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    comp
    rd
  barrierColor2
    cmd
    t.gbtRt2Normal.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2
    cmd
    t.gbtRt3Velocity.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2
    cmd
    t.gbtRt0Albedo.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_GENERAL
    (rd .|. wr)
    comp
  barrierColor2
    cmd
    t.gbtRt1Material.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_GENERAL
    (rd .|. wr)
    comp
  unless (null fi.sfiDecals) $
    dispatchComputeWords
      cmd
      h.fghDecalStage
      [fw wf, fw hf, fw (1.0 / wf), fw (1.0 / hf), fromIntegral (min 16 (length fi.sfiDecals)), 0, 0, 0]
      h.fghIntW
      h.fghIntH
  barrierColor2
    cmd
    t.gbtRt0Albedo.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2
    cmd
    t.gbtRt1Material.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- Full Reversed-Z Min-Z pyramid reduction.
  let dims =
        (h.fghIntW, h.fghIntH)
          : [ (max 1 (h.fghHizPyramid.gimcWidth `div` (2 ^ l)), max 1 (h.fghHizPyramid.gimcHeight `div` (2 ^ l)))
            | l <- [0 .. h.fghHizPyramid.gimcMipLevels - 1]
            ]
  forM_ (zip3 [0 :: Word32 ..] (zip dims (drop 1 dims)) h.fghMinzStages) $ \(lvl, ((sw, sh), (dw, dh)), st) -> do
    mipBarrier
      cmd
      h.fghHizPyramid.gimcImage
      lvl
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      comp
      rd
      comp
      wr
    dispatchComputeWords cmd st [sw, sh, dw, dh] dw dh
    mipBarrier
      cmd
      h.fghHizPyramid.gimcImage
      lvl
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      comp
      wr
      comp
      rd

recordGiAndClusterCull :: Vk.CommandBuffer -> FullGfxHandles -> ShowcaseFrameInputs -> IO ()
recordGiAndClusterCull cmd h fi = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      w = h.fghIntW
      ht = h.fghIntH
      wf = fromIntegral w :: Float
      hf = fromIntegral ht :: Float
      scr = [fw wf, fw hf, fw (1.0 / wf), fw (1.0 / hf)]
      fiF = fw (fromIntegral fi.sfiFrameIndex)
  mapM_
    (\img -> barrierColor2 cmd img.giImage Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp)
    [h.fghGtaoImg, h.fghSsrImg, h.fghSsgiImg]
  dispatchComputeWords cmd h.fghGtaoStage (scr <> [fw 2.8, fw 3.0, fw 0.03, fiF]) w ht
  dispatchComputeWords cmd h.fghSsrStage (scr <> [fw 18.0, fw 0.55, fw 0.45, fw 1.0]) w ht
  dispatchComputeWords cmd h.fghSsgiStage (scr <> [fw 4.5, fw 1.35, fw 0.65, fiF]) w ht
  mapM_
    ( \img ->
        barrierColor2
          cmd
          img.giImage
          Vk.IMAGE_LAYOUT_GENERAL
          Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
          rd
          comp
    )
    [h.fghGtaoImg, h.fghSsrImg, h.fghSsgiImg]
  dispatchComputeGroups cmd h.fghClusterStage [] 4 3 4
  cmdBufferBarrier2 cmd h.fghClusterGridSsbo.gbBuffer 0 h.fghClusterGridSsbo.gbSize comp wr comp rd

recordFroxelFogUltra :: Vk.CommandBuffer -> FullGfxHandles -> IO ()
recordFroxelFogUltra cmd h = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      tr = Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
  barrierColor2 cmd h.fghFroxelRaw.gi3Image Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  dispatchComputeGroups cmd h.fghFroxelInjStage [] 20 12 8
  barrierColor2
    cmd
    h.fghFroxelRaw.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_READ_BIT
    tr
  barrierColor2
    cmd
    h.fghFroxelHist.gi3Image
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    tr
  Vk.cmdCopyImage
    cmd
    h.fghFroxelRaw.gi3Image
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    h.fghFroxelHist.gi3Image
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    ( V.singleton
        ( Vk.ImageCopy
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D 80 45 32)
        )
    )
  barrierColor2
    cmd
    h.fghFroxelHist.gi3Image
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2
    cmd
    h.fghFroxelRaw.gi3Image
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2 cmd h.fghFroxelInt.gi3Image Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  dispatchComputeWords cmd h.fghFroxelIntStage [fw 160.0, fw 1.15, 1, 0] 80 45
  barrierColor2
    cmd
    h.fghFroxelInt.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

recordDeferredLightingUltra :: Vk.CommandBuffer -> FullGfxHandles -> IO ()
recordDeferredLightingUltra cmd h = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
  barrierColor2
    cmd
    h.fghLitImg.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    comp
  dispatchComputeWords cmd h.fghLitStage [] h.fghIntW h.fghIntH
  barrierColor2
    cmd
    h.fghLitImg.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.ACCESS_2_SHADER_READ_BIT
    comp

recordAtmoAndTranslucent ::
  Vk.CommandBuffer -> FullGfxHandles -> ShowcaseFrameInputs -> Word32 -> [ShowcaseDrawItem] -> IO ()
recordAtmoAndTranslucent cmd h fi stdCount otherDraws = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      hi = h.fghPostFx.pfrHdrInternal
      ext = Vk.Extent2D h.fghIntW h.fghIntH
      opts = fi.sfiOptions
      covOv = if opts.uroEnableClouds then opts.uroCloudCoverage else 0.0
      totality =
        if opts.uroEclipseProgress <= 1.5
          then max 0.0 (min 1.0 (1.0 - abs opts.uroEclipseProgress / 0.35))
          else 0.0
      celPc =
        defaultCelestialEnvPc opts.uroMoonPhase opts.uroEclipseProgress totality covOv opts.uroRainIntensity
  mipBarrier
    cmd
    hi.gimcImage
    0
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_GENERAL
    comp
    Vk13.ACCESS_2_SHADER_READ_BIT
    comp
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE h.fghAtmoCompStage.csPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    h.fghAtmoCompStage.csPipeLayout
    0
    (V.singleton h.fghAtmoCompStage.csDescSet)
    V.empty
  with celPc $ \ptr ->
    Vk.cmdPushConstants
      cmd
      h.fghAtmoCompStage.csPipeLayout
      Vk.SHADER_STAGE_COMPUTE_BIT
      0
      64
      (castPtr ptr)
  Vk.cmdDispatch cmd ((h.fghIntW + 7) `div` 8) ((h.fghIntH + 7) `div` 8) 1
  recordCopyHdrOpaque cmd h.fghPostFx
  depthBarrier
    cmd
    h.fghGBuffer.gbtDepth.giImage
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
    comp
    Vk13.ACCESS_2_SHADER_READ_BIT
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT)
    (Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_SHADER_READ_BIT)
  let cAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = hdrMip0View hi
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      dAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = h.fghGBuffer.gbtDepth.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_NONE
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      indexed = zip [stdCount ..] otherDraws
      drawTrans pipe sets key = do
        let ds = [(idx, d) | (idx, d) <- indexed, d.sdiArchetype == key]
        unless (null ds) $ do
          Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe.ftpPipeline
          Vk.cmdBindDescriptorSets
            cmd
            Vk.PIPELINE_BIND_POINT_GRAPHICS
            pipe.ftpPipeLayout
            0
            (V.fromList sets)
            V.empty
          with (GBufferPushConstants 0 0 0.0 0.0) $ \ptr ->
            Vk.cmdPushConstants
              cmd
              pipe.ftpPipeLayout
              (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
              0
              16
              (castPtr ptr)
          forM_ ds $ \(idx, d) ->
            forM_ (Map.lookup d.sdiMesh h.fghMeshes) $ \sl ->
              Vk.cmdDrawIndexed cmd sl.masIndexCount 1 sl.masFirstIndex sl.masVertexOffset idx
  Vk13.cmdBeginRendering
    cmd
    ( zero
        { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
        , Vk13.layerCount = 1
        , Vk13.colorAttachments = V.singleton cAtt
        , Vk13.depthAttachment = Just dAtt
        }
    )
  Vk.cmdSetViewport
    cmd
    0
    (V.singleton (Vk.Viewport 0 0 (fromIntegral h.fghIntW) (fromIntegral h.fghIntH) 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton h.fghArena.gaVertexBuffer.gbBuffer) (V.singleton 0)
  Vk.cmdBindIndexBuffer cmd h.fghArena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
  drawTrans h.fghWaterPipe [h.fghBindless.gbtDescSet, h.fghWaterSet1] "water"
  drawTrans h.fghStylizedFxPipe [h.fghBindless.gbtDescSet] "stylized_fx"
  Vk13.cmdEndRendering cmd

recordAovOverlayIntoLdr :: Vk.CommandBuffer -> FullGfxHandles -> DebugAovTarget -> IO ()
recordAovOverlayIntoLdr cmd h target = do
  let tr = Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      (vTy, view) = case target of
        AovGBufferAlbedo -> (AovTexture2D, h.fghGBuffer.gbtRt0Albedo.giView)
        AovGBufferMaterial -> (AovTexture2D, h.fghGBuffer.gbtRt1Material.giView)
        AovGBufferNormal -> (AovTexture2D, h.fghGBuffer.gbtRt2Normal.giView)
        AovGBufferVelocity -> (AovTexture2D, h.fghGBuffer.gbtRt3Velocity.giView)
        AovDepth -> (AovTexture2D, h.fghGBuffer.gbtDepth.giView)
        AovCsmAtlas -> (AovTexture2D, h.fghShadows.sarCsmAtlas.giView)
        AovDpsmAtlas -> (AovTexture2D, h.fghShadows.sarDpsmAtlas.giView)
        AovGtao -> (AovTexture2D, h.fghGtaoImg.giView)
        AovSsr -> (AovTexture2D, h.fghSsrImg.giView)
        AovSsgi -> (AovTexture2D, h.fghSsgiImg.giView)
        AovFroxelSlice -> (AovTexture3D, h.fghFroxelInt.gi3View)
        AovOceanIfft -> (AovTexture2D, h.fghOcean.iorNormalVar.giView)
        AovBloom -> case h.fghPostFx.pfrBloomMips of
          (m0 : _) -> (AovTexture2D, m0.giView)
          [] -> (AovTexture2D, h.fghLitImg.giView)
        _ -> (AovTexture2D, h.fghLitImg.giView)
      cfg = defaultAovInspectConfig {aicEnabled = True, aicSliceOrLayer = Just 8}
  barrierColor2
    cmd
    h.fghPostFx.pfrLdrFinal.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    tr
  recordAovLiveView h.fghAov cmd vTy view cfg h.fghPostFx.pfrLdrFinal.giImage h.fghDispW h.fghDispH
  barrierColor2
    cmd
    h.fghPostFx.pfrLdrFinal.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_GENERAL
    (Vk13.ACCESS_2_SHADER_READ_BIT .|. Vk13.ACCESS_2_SHADER_WRITE_BIT)
    comp
