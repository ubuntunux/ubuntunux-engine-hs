{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Real Vulkan 1.3 `CompiledRenderGraph` core 6-pass executor (`Phase 7-C`):
-- `z_prepass -> shadow_csm -> main_pbr -> sprite_flipbook -> lookdev_postfx.comp -> ui_overlay`.
module Ubx.Render.Vk.GraphExec
  ( GraphExecOutput (..)
  , GraphExecutor (..)
  , createGraphExecutor
  , destroyGraphExecutor
  , runCoreGraphOffscreen
  , runCoreGraphFastFrame
  )
where

import Control.Monad (when)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (Ptr, castPtr)
import Ubx.Core.Math (Vec4 (..), mat4Identity)
import Ubx.Core.Schema (RenderFramePacket (..))
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.LookDevPostFx (LookDevPostFxSettings, lookdevSettingsToComputeParams)
import Ubx.Render.RenderGraph (CompiledRenderGraph (..), RenderFeature (..), RenderPassNode (..))
import Ubx.Render.SpriteFlipbook (defaultPyroFlipbook, quantizeFlipbookFrame)
import Ubx.Render.Types (DrawPushConstants (..), ValidationCounters)
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2, readValidationCounters)
import Ubx.Render.Vk.GraphAssets
import Ubx.Render.Vk.GraphPipes (GraphExecutor (..), createGraphExecutor, destroyGraphExecutor)
import Ubx.Render.Vk.MeshCache (GpuMeshCache (..), GpuMeshEntry (..), recordMultiMeshScenePass)
import Ubx.Render.Vk.Offscreen (uploadCameraUniform)
import Ubx.Render.Vk.Pipeline (StaticPbrPipeline (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data GraphExecOutput = GraphExecOutput
  { geoHdrRgba :: !(VS.Vector Word8)
  , geoPostFxRgba :: !(VS.Vector Word8)
  , geoFinalUiRgba :: !(VS.Vector Word8)
  , geoFinalPng :: !ByteString
  , geoGpuFrameMs :: !Double
  , geoExecutedPasses :: ![Text]
  , geoCounters :: !ValidationCounters
  }

recordSpriteOverlay ::
  GraphExecutor ->
  Vk.CommandBuffer ->
  GpuImage ->
  Vk.DescriptorSet ->
  SpritePC ->
  Word32 ->
  Word32 ->
  IO ()
recordSpriteOverlay ge cmd target ds spPc firstV countV = do
  let fw = fromIntegral ge.geWidth :: Float
      fh = fromIntegral ge.geHeight :: Float
      ext = Vk.Extent2D ge.geWidth ge.geHeight
      cAtt :: Vk13.RenderingAttachmentInfo '[]
      cAtt =
        zero
          { Vk13.imageView = target.giView
          , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
          , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
          , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
          }
      rInfo :: Vk13.RenderingInfo '[]
      rInfo =
        zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton (SomeStruct cAtt)
          }
  Vk13.cmdBeginRendering cmd rInfo
  Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 fw fh 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS ge.geSpritePipe
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_GRAPHICS
    ge.geSpriteLayout
    0
    (V.singleton ds)
    V.empty
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton ge.geSpriteVb.gbBuffer) (V.singleton 0)
  with spPc $ \p ->
    Vk.cmdPushConstants
      cmd
      ge.geSpriteLayout
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      0
      96
      (castPtr p)
  Vk.cmdDraw cmd countV 1 firstV 0
  Vk13.cmdEndRendering cmd

runCoreGraphOffscreen ::
  GraphExecutor ->
  CompiledRenderGraph ->
  GpuMeshCache ->
  RenderFramePacket ->
  LookDevPostFxSettings ->
  Float ->
  Text ->
  IO GraphExecOutput
runCoreGraphOffscreen ge graph mc pkt lookCfg timeSec hudText = do
  uploadCameraUniform ge.geCtx ge.geCamUbo pkt.rfpCamera ge.geWidth ge.geHeight
  let activeSet = Set.fromList (map (.rpnFeature) graph.crgActivePasses)
      hasF f = Set.member f activeSet
      (celIdx, _) = quantizeFlipbookFrame timeSec defaultPyroFlipbook
      (u0, v0) = (fromIntegral (celIdx `mod` 4) * 0.25, fromIntegral (celIdx `div` 4) * 0.25)
      fw = fromIntegral ge.geWidth :: Float
      fh = fromIntegral ge.geHeight :: Float
      flipQuads =
        quadVerts
          (fw * 0.42)
          (fh * 0.34)
          (fw * 0.58)
          (fh * 0.62)
          u0
          v0
          (u0 + 0.25)
          (v0 + 0.25)
          (Vec4 1 1 1 1)
      uiBar x0 y0 x1 y1 = quadVerts x0 y0 x1 y1 0.002 0.002 0.012 0.012
      uiQuads =
        uiBar 24 20 (fw - 24) 68 (Vec4 0.06 0.07 0.10 0.84)
          <> uiBar 32 (fh - 38) (32 + fw * 0.28) (fh - 22) (Vec4 0.86 0.22 0.18 0.95)
          <> uiBar (fw * 0.36) (fh - 38) (fw * 0.62) (fh - 22) (Vec4 0.95 0.72 0.16 0.95)
          <> uiBar (fw * 0.68) (fh - 38) (fw - 32) (fh - 22) (Vec4 0.20 0.55 0.92 0.95)
          <> buildTextQuads ge.geGlyphUvs 38 30 (Vec4 0.98 0.96 0.88 1.0) hudText
      allQuads = take 4096 (flipQuads <> uiQuads)
      flipCnt = fromIntegral (length flipQuads) :: Word32
      uiCnt = fromIntegral (min (4096 - length flipQuads) (length uiQuads)) :: Word32
      spPc = SpritePC (orthoPx ge.geWidth ge.geHeight) (Vec4 1 1 1 1) (Vec4 0 0.01 (1 / fw) (1 / fh))
      pcPost = lookdevSettingsToComputeParams ge.geWidth ge.geHeight lookCfg
  ptr <- Vk.mapMemory ge.geCtx.vcDevice ge.geSpriteVb.gbMemory 0 ge.geSpriteVb.gbSize zero
  pokeArray (castPtr ptr) allQuads
  Vk.unmapMemory ge.geCtx.vcDevice ge.geSpriteVb.gbMemory

  let readImgRgba img = do
        oneShotCmd ge.geCtx $ \cmd -> do
          cmdImageBarrier2
            cmd
            img.giImage
            Vk.IMAGE_ASPECT_COLOR_BIT
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
            Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
            Vk13.ACCESS_2_TRANSFER_READ_BIT
          let reg =
                Vk.BufferImageCopy
                  0
                  0
                  0
                  (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                  (Vk.Offset3D 0 0 0)
                  (Vk.Extent3D ge.geWidth ge.geHeight 1)
          Vk.cmdCopyImageToBuffer
            cmd
            img.giImage
            Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
            ge.geReadback.gbBuffer
            (V.singleton reg)
          cmdImageBarrier2
            cmd
            img.giImage
            Vk.IMAGE_ASPECT_COLOR_BIT
            Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
            Vk13.ACCESS_2_TRANSFER_READ_BIT
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
        let nb = fromIntegral ge.geWidth * fromIntegral ge.geHeight * 4 :: Int
        rp <- Vk.mapMemory ge.geCtx.vcDevice ge.geReadback.gbMemory 0 (fromIntegral nb) zero
        mv <- VSM.new nb
        VSM.unsafeWith mv $ \dst -> copyBytes dst (castPtr rp :: Ptr Word8) nb
        Vk.unmapMemory ge.geCtx.vcDevice ge.geReadback.gbMemory
        VS.unsafeFreeze mv

  oneShotCmd ge.geCtx $ \cmd -> do
    Vk.cmdResetQueryPool cmd ge.geQueryPool 0 2
    Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_TOP_OF_PIPE_BIT ge.geQueryPool 0
    let depthSt = Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT
    cmdImageBarrier2
      cmd
      ge.geDepthImg.giImage
      Vk.IMAGE_ASPECT_DEPTH_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      depthSt
      Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    when (hasF FeatureZPrepass) $ do
      let dAtt :: Vk13.RenderingAttachmentInfo '[]
          dAtt =
            zero
              { Vk13.imageView = ge.geDepthImg.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              }
      Vk13.cmdBeginRendering
        cmd
        ( zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geWidth ge.geHeight)
            , Vk13.layerCount = 1
            , Vk13.depthAttachment = Just (SomeStruct dAtt)
            } ::
            Vk13.RenderingInfo '[]
        )
      Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 fw fh 0 1))
      Vk.cmdSetScissor
        cmd
        0
        (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geWidth ge.geHeight)))
      Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS ge.geDepthPipe
      Vk.cmdBindDescriptorSets
        cmd
        Vk.PIPELINE_BIND_POINT_GRAPHICS
        ge.gePbrPipe.sppPipelineLayout
        0
        (V.singleton ge.gePbrPipe.sppDescSet)
        V.empty
      Vk.cmdBindVertexBuffers cmd 0 (V.singleton mc.gmcFallback.gmeVertexBuf.gbBuffer) (V.singleton 0)
      Vk.cmdBindIndexBuffer cmd mc.gmcFallback.gmeIndexBuf.gbBuffer 0 Vk.INDEX_TYPE_UINT32
      let zPc = DrawPushConstants mat4Identity (Vec4 1 1 1 1) (Vec4 0.5 0.5 1 0)
      with zPc $ \p ->
        Vk.cmdPushConstants
          cmd
          ge.gePbrPipe.sppPipelineLayout
          (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
          0
          96
          (castPtr p)
      Vk.cmdDrawIndexed cmd mc.gmcFallback.gmeIndexCount 1 0 0 0
      Vk13.cmdEndRendering cmd
      cmdImageBarrier2
        cmd
        ge.geDepthImg.giImage
        Vk.IMAGE_ASPECT_DEPTH_BIT
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        depthSt
        Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
        depthSt
        (Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT)
    when (hasF FeatureShadow) $ do
      cmdImageBarrier2
        cmd
        ge.geShadowImg.giImage
        Vk.IMAGE_ASPECT_DEPTH_BIT
        Vk.IMAGE_LAYOUT_UNDEFINED
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
        zero
        depthSt
        Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
      let sAtt :: Vk13.RenderingAttachmentInfo '[]
          sAtt =
            zero
              { Vk13.imageView = ge.geShadowImg.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              }
      Vk13.cmdBeginRendering
        cmd
        ( zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geShadowSize ge.geShadowSize)
            , Vk13.layerCount = 1
            , Vk13.depthAttachment = Just (SomeStruct sAtt)
            } ::
            Vk13.RenderingInfo '[]
        )
      Vk13.cmdEndRendering cmd
    cmdImageBarrier2
      cmd
      ge.geHdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    _ <-
      recordMultiMeshScenePass
        cmd
        ge.gePbrPipe
        mc
        ge.geHdrImg.giView
        ge.geDepthImg.giView
        ge.geWidth
        ge.geHeight
        pkt
    when (hasF FeatureSprite2d && flipCnt > 0) $
      recordSpriteOverlay ge cmd ge.geHdrImg ge.geSpriteFlipSet spPc 0 flipCnt
    Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT ge.geQueryPool 1

  hdrRgba <- readImgRgba ge.geHdrImg
  oneShotCmd ge.geCtx $ \cmd -> do
    cmdImageBarrier2
      cmd
      ge.geHdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_READ_BIT
    cmdImageBarrier2
      cmd
      ge.geLdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_WRITE_BIT
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE ge.gePostPipe
    Vk.cmdBindDescriptorSets
      cmd
      Vk.PIPELINE_BIND_POINT_COMPUTE
      ge.gePostLayout
      0
      (V.singleton ge.gePostSet)
      V.empty
    with pcPost $ \p -> Vk.cmdPushConstants cmd ge.gePostLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 48 (castPtr p)
    Vk.cmdDispatch cmd ((ge.geWidth + 7) `div` 8) ((ge.geHeight + 7) `div` 8) 1
    cmdImageBarrier2
      cmd
      ge.geLdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)
  postFxRgba <- readImgRgba ge.geLdrImg
  when (hasF FeatureUi && uiCnt > 0) $ oneShotCmd ge.geCtx $ \cmd -> recordSpriteOverlay ge cmd ge.geLdrImg ge.geSpriteUiSet spPc flipCnt uiCnt
  finalRgba <- readImgRgba ge.geLdrImg
  ts <- allocaArray 2 $ \(p :: Ptr Word64) -> do
    _ <-
      Vk.getQueryPoolResults ge.geCtx.vcDevice ge.geQueryPool 0 2 16 (castPtr p) 8 Vk.QUERY_RESULT_64_BIT
    peekArray 2 p
  let gpuMs = case ts of
        [t0, t1] | t1 >= t0 -> fromIntegral (t1 - t0) * ge.geCtx.vcTimestampPeriodNs / 1.0e6
        _ -> 0.0
  ctrs <- readValidationCounters ge.geCtx
  pure
    ( GraphExecOutput
        hdrRgba
        postFxRgba
        finalRgba
        (encodeRgba8Png ge.geWidth ge.geHeight finalRgba)
        gpuMs
        (map (.rpnName) graph.crgActivePasses)
        ctrs
    )

-- | Single-submission 6-pass core RenderGraph frame with no CPU readback or PNG encode (for real-time timing).
runCoreGraphFastFrame ::
  GraphExecutor ->
  CompiledRenderGraph ->
  GpuMeshCache ->
  RenderFramePacket ->
  LookDevPostFxSettings ->
  Float ->
  Text ->
  IO (Double, ValidationCounters)
runCoreGraphFastFrame ge graph mc pkt lookCfg timeSec hudText = do
  uploadCameraUniform ge.geCtx ge.geCamUbo pkt.rfpCamera ge.geWidth ge.geHeight
  let activeSet = Set.fromList (map (.rpnFeature) graph.crgActivePasses)
      hasF f = Set.member f activeSet
      (celIdx, _) = quantizeFlipbookFrame timeSec defaultPyroFlipbook
      (u0, v0) = (fromIntegral (celIdx `mod` 4) * 0.25, fromIntegral (celIdx `div` 4) * 0.25)
      fw = fromIntegral ge.geWidth :: Float
      fh = fromIntegral ge.geHeight :: Float
      flipQuads =
        quadVerts
          (fw * 0.42)
          (fh * 0.34)
          (fw * 0.58)
          (fh * 0.62)
          u0
          v0
          (u0 + 0.25)
          (v0 + 0.25)
          (Vec4 1 1 1 1)
      uiBar x0 y0 x1 y1 = quadVerts x0 y0 x1 y1 0.002 0.002 0.012 0.012
      uiQuads =
        uiBar 24 20 (fw - 24) 68 (Vec4 0.06 0.07 0.10 0.84)
          <> uiBar 32 (fh - 38) (32 + fw * 0.28) (fh - 22) (Vec4 0.86 0.22 0.18 0.95)
          <> uiBar (fw * 0.36) (fh - 38) (fw * 0.62) (fh - 22) (Vec4 0.95 0.72 0.16 0.95)
          <> uiBar (fw * 0.68) (fh - 38) (fw - 32) (fh - 22) (Vec4 0.20 0.55 0.92 0.95)
          <> buildTextQuads ge.geGlyphUvs 38 30 (Vec4 0.98 0.96 0.88 1.0) hudText
      allQuads = take 4096 (flipQuads <> uiQuads)
      flipCnt = fromIntegral (length flipQuads) :: Word32
      uiCnt = fromIntegral (min (4096 - length flipQuads) (length uiQuads)) :: Word32
      spPc = SpritePC (orthoPx ge.geWidth ge.geHeight) (Vec4 1 1 1 1) (Vec4 0 0.01 (1 / fw) (1 / fh))
      pcPost = lookdevSettingsToComputeParams ge.geWidth ge.geHeight lookCfg
      zPc = DrawPushConstants mat4Identity (Vec4 1 1 1 1) (Vec4 0.5 0.5 1 0)
  ptr <- Vk.mapMemory ge.geCtx.vcDevice ge.geSpriteVb.gbMemory 0 ge.geSpriteVb.gbSize zero
  pokeArray (castPtr ptr) allQuads
  Vk.unmapMemory ge.geCtx.vcDevice ge.geSpriteVb.gbMemory
  oneShotCmd ge.geCtx $ \cmd -> do
    Vk.cmdResetQueryPool cmd ge.geQueryPool 0 2
    Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_TOP_OF_PIPE_BIT ge.geQueryPool 0
    let depthSt = Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT
    cmdImageBarrier2
      cmd
      ge.geDepthImg.giImage
      Vk.IMAGE_ASPECT_DEPTH_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      depthSt
      Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    when (hasF FeatureZPrepass) $ do
      let dAtt :: Vk13.RenderingAttachmentInfo '[]
          dAtt =
            zero
              { Vk13.imageView = ge.geDepthImg.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              }
      Vk13.cmdBeginRendering
        cmd
        ( zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geWidth ge.geHeight)
            , Vk13.layerCount = 1
            , Vk13.depthAttachment = Just (SomeStruct dAtt)
            } ::
            Vk13.RenderingInfo '[]
        )
      Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 fw fh 0 1))
      Vk.cmdSetScissor
        cmd
        0
        (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geWidth ge.geHeight)))
      Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS ge.geDepthPipe
      Vk.cmdBindDescriptorSets
        cmd
        Vk.PIPELINE_BIND_POINT_GRAPHICS
        ge.gePbrPipe.sppPipelineLayout
        0
        (V.singleton ge.gePbrPipe.sppDescSet)
        V.empty
      Vk.cmdBindVertexBuffers cmd 0 (V.singleton mc.gmcFallback.gmeVertexBuf.gbBuffer) (V.singleton 0)
      Vk.cmdBindIndexBuffer cmd mc.gmcFallback.gmeIndexBuf.gbBuffer 0 Vk.INDEX_TYPE_UINT32
      with zPc $ \p ->
        Vk.cmdPushConstants
          cmd
          ge.gePbrPipe.sppPipelineLayout
          (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
          0
          96
          (castPtr p)
      Vk.cmdDrawIndexed cmd mc.gmcFallback.gmeIndexCount 1 0 0 0
      Vk13.cmdEndRendering cmd
      cmdImageBarrier2
        cmd
        ge.geDepthImg.giImage
        Vk.IMAGE_ASPECT_DEPTH_BIT
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        depthSt
        Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
        depthSt
        (Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT)
    when (hasF FeatureShadow) $ do
      cmdImageBarrier2
        cmd
        ge.geShadowImg.giImage
        Vk.IMAGE_ASPECT_DEPTH_BIT
        Vk.IMAGE_LAYOUT_UNDEFINED
        Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
        Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
        zero
        depthSt
        Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
      let sAtt :: Vk13.RenderingAttachmentInfo '[]
          sAtt =
            zero
              { Vk13.imageView = ge.geShadowImg.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              }
      Vk13.cmdBeginRendering
        cmd
        ( zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D ge.geShadowSize ge.geShadowSize)
            , Vk13.layerCount = 1
            , Vk13.depthAttachment = Just (SomeStruct sAtt)
            } ::
            Vk13.RenderingInfo '[]
        )
      Vk13.cmdEndRendering cmd
    cmdImageBarrier2
      cmd
      ge.geHdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    _ <-
      recordMultiMeshScenePass
        cmd
        ge.gePbrPipe
        mc
        ge.geHdrImg.giView
        ge.geDepthImg.giView
        ge.geWidth
        ge.geHeight
        pkt
    when (hasF FeatureSprite2d && flipCnt > 0) $
      recordSpriteOverlay ge cmd ge.geHdrImg ge.geSpriteFlipSet spPc 0 flipCnt
    cmdImageBarrier2
      cmd
      ge.geHdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_READ_BIT
    cmdImageBarrier2
      cmd
      ge.geLdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_WRITE_BIT
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE ge.gePostPipe
    Vk.cmdBindDescriptorSets
      cmd
      Vk.PIPELINE_BIND_POINT_COMPUTE
      ge.gePostLayout
      0
      (V.singleton ge.gePostSet)
      V.empty
    with pcPost $ \p -> Vk.cmdPushConstants cmd ge.gePostLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 48 (castPtr p)
    Vk.cmdDispatch cmd ((ge.geWidth + 7) `div` 8) ((ge.geHeight + 7) `div` 8) 1
    cmdImageBarrier2
      cmd
      ge.geLdrImg.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_STORAGE_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)
    when (hasF FeatureUi && uiCnt > 0) $
      recordSpriteOverlay ge cmd ge.geLdrImg ge.geSpriteUiSet spPc flipCnt uiCnt
    Vk.cmdWriteTimestamp cmd Vk.PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT ge.geQueryPool 1
  ts <- allocaArray 2 $ \(p :: Ptr Word64) -> do
    _ <-
      Vk.getQueryPoolResults ge.geCtx.vcDevice ge.geQueryPool 0 2 16 (castPtr p) 8 Vk.QUERY_RESULT_64_BIT
    peekArray 2 p
  let gpuMs = case ts of
        [t0, t1] | t1 >= t0 -> fromIntegral (t1 - t0) * ge.geCtx.vcTimestampPeriodNs / 1.0e6
        _ -> 0.0
  ctrs <- readValidationCounters ge.geCtx
  pure (gpuMs, ctrs)
