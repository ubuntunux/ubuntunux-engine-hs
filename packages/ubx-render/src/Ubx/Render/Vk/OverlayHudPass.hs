{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | `1.0x` native Korean HUD & 3D DebugWire overlay pass and `present_srgb` blit.
module Ubx.Render.Vk.OverlayHudPass
  ( rasterHudRgba
  , recordNative1xOverlay
  , recordPresentSrgb
  )
where

import Control.Monad (forM_, when)
import Data.Bits ((.|.))
import Data.IORef (readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (pokeArray, withArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (castPtr)
import Ubx.Core.Math (Mat4, Vec3, Vec4, mat4Identity)
import Ubx.Render.Font (FontAtlas (..), GlyphBitmap (..))
import Ubx.Render.UltraOptions (UltraRenderOptions (..))
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.FullGfxTypes (DebugWireVertex (..), FullGfxOutput (..))
import Ubx.Render.Vk.ParticlesOverlayTypes
  ( ParticlesOverlayResources (..)
  , hudH
  , hudW
  , maxWireVerts
  )
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

rasterHudRgba :: FontAtlas -> [Text] -> IO (VS.Vector Word8)
rasterHudRgba atlas linesTxt = do
  let w = fromIntegral hudW :: Int
      h = fromIntegral hudH :: Int
  buf <- VSM.replicate (w * h * 4) 0
  forM_ [0 .. h - 1] $ \py -> forM_ [0 .. w - 1] $ \px -> do
    let i = (py * w + px) * 4
        b = px < 2 || px >= w - 2 || py < 2 || py >= h - 2
    VSM.write buf i (if b then 212 else 14)
    VSM.write buf (i + 1) (if b then 176 else 20)
    VSM.write buf (i + 2) (if b then 82 else 30)
    VSM.write buf (i + 3) (if b then 235 else 196)
  let drawLine rowY txt = go 12 (T.unpack txt)
       where
        go _ [] = pure ()
        go curX (c : cs) = case Map.lookup c atlas.faGlyphs of
          Nothing -> go (curX + 7) cs
          Just g -> do
            let x0 = curX + g.gbBearingX
                y0 = rowY - g.gbBearingY + atlas.faPixelHeight
                gw = max 1 g.gbWidth
            forM_ [0 .. VS.length g.gbAlpha - 1] $ \idx -> do
              let a = g.gbAlpha VS.! idx
                  px = x0 + (idx `mod` gw)
                  py = y0 + (idx `div` gw)
              when (a > 16 && px >= 0 && px < w && py >= 0 && py < h) $ do
                let o = (py * w + px) * 4
                    af = fromIntegral a / 255.0 :: Float
                    mixC ob fg = round (min 255 (fromIntegral ob * (1 - af) + fg * af))
                oldR <- VSM.read buf o
                oldG <- VSM.read buf (o + 1)
                oldB <- VSM.read buf (o + 2)
                VSM.write buf o (mixC oldR 244)
                VSM.write buf (o + 1) (mixC oldG 238)
                VSM.write buf (o + 2) (mixC oldB 212)
                VSM.write buf (o + 3) 245
            go (curX + g.gbAdvance) cs
  let renderRow (li, rawLine) = case T.stripPrefix "HPBAR:" rawLine of
        Nothing -> drawLine (8 + li * 22) rawLine
        Just rest -> do
          let (pctTxt, labelPart) = T.breakOn ":" rest
              labelTxt = fromMaybe labelPart (T.stripPrefix ":" labelPart)
              pct = case TR.decimal pctTxt of
                Right (n :: Int, _) -> max 0 (min 100 n)
                Left _ -> 0
              barX0 = 12
              barX1 = 498
              barY0 = 92
              barY1 = 104
              fillX = barX0 + ((barX1 - barX0) * pct) `div` 100
          forM_ [barY0 .. barY1] $ \py ->
            forM_ [barX0 .. barX1] $ \px -> do
              let o = (py * w + px) * 4
                  border = py == barY0 || py == barY1 || px == barX0 || px == barX1
                  filled = px < fillX
                  (r, g, b)
                    | border = (212, 176, 82)
                    | filled = (216, 52, 48)
                    | otherwise = (40, 22, 26)
              VSM.write buf o r
              VSM.write buf (o + 1) g
              VSM.write buf (o + 2) b
              VSM.write buf (o + 3) 245
          drawLine 70 labelTxt
  mapM_ renderRow (zip [0 :: Int ..] (take 4 linesTxt))
  VS.unsafeFreeze buf

recordNative1xOverlay ::
  VkContext ->
  Vk.CommandBuffer ->
  ParticlesOverlayResources ->
  GpuImage ->
  Mat4 ->
  [(Vec3, Vec3, Vec4)] ->
  [Text] ->
  UltraRenderOptions ->
  IO ()
recordNative1xOverlay ctx cmd res ldrFinal vp wires hudLines opts = do
  let dev = ctx.vcDevice
      dw = res.porDispW
      dh = res.porDispH
      wireVerts = take maxWireVerts (concatMap (\(a, b, c) -> [DebugWireVertex a c, DebugWireVertex b c]) wires)
  when (opts.uroShowHud && not (null hudLines)) $ do
    prevLines <- readIORef res.porLastHudLines
    when (prevLines /= hudLines) $ do
      writeIORef res.porLastHudLines hudLines
      rgba <- rasterHudRgba res.porFontAtlas hudLines
      let byteLen = VS.length rgba
      sPtr <- Vk.mapMemory dev res.porHudStaging.gbMemory 0 (fromIntegral byteLen) zero
      VS.unsafeWith rgba $ \src -> copyBytes (castPtr sPtr) src byteLen
      Vk.unmapMemory dev res.porHudStaging.gbMemory
      cmdImageBarrier2Ex
        cmd
        res.porHudImg.giImage
        Vk.IMAGE_ASPECT_COLOR_BIT
        0
        1
        0
        1
        Vk.QUEUE_FAMILY_IGNORED
        Vk.QUEUE_FAMILY_IGNORED
        Vk.IMAGE_LAYOUT_UNDEFINED
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
        zero
        Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
        Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk.cmdCopyBufferToImage
        cmd
        res.porHudStaging.gbBuffer
        res.porHudImg.giImage
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        ( V.singleton
            ( Vk.BufferImageCopy
                0
                0
                0
                (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                (Vk.Offset3D 0 0 0)
                (Vk.Extent3D hudW hudH 1)
            )
        )
      cmdImageBarrier2Ex
        cmd
        res.porHudImg.giImage
        Vk.IMAGE_ASPECT_COLOR_BIT
        0
        1
        0
        1
        Vk.QUEUE_FAMILY_IGNORED
        Vk.QUEUE_FAMILY_IGNORED
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
        Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
        Vk13.ACCESS_2_TRANSFER_WRITE_BIT
        Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
        Vk13.ACCESS_2_SHADER_READ_BIT
  when (opts.uroShowDebugWire && not (null wireVerts)) $ do
    wPtr <- Vk.mapMemory dev res.porWireVbo.gbMemory 0 res.porWireVbo.gbSize zero
    pokeArray (castPtr wPtr) wireVerts
    Vk.unmapMemory dev res.porWireVbo.gbMemory
  if opts.uroShowDebugWire || opts.uroShowHud
    then do
      barrierColor2
        cmd
        ldrFinal.giImage
        Vk.IMAGE_LAYOUT_GENERAL
        Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
        (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)
        Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      let cAtt =
            SomeStruct
              ( zero
                  { Vk13.imageView = ldrFinal.giView
                  , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                  , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
                  , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                  } ::
                  Vk13.RenderingAttachmentInfo '[]
              )
          ext = Vk.Extent2D dw dh
      Vk13.cmdBeginRendering
        cmd
        ( zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
            , Vk13.layerCount = 1
            , Vk13.colorAttachments = V.singleton cAtt
            }
        )
      Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral dw) (fromIntegral dh) 0 1))
      Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
      when (opts.uroShowDebugWire && not (null wireVerts)) $ do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS res.porWirePipeline
        with vp $ \ptr -> Vk.cmdPushConstants cmd res.porWirePipeLayout Vk.SHADER_STAGE_VERTEX_BIT 0 64 (castPtr ptr)
        Vk.cmdBindVertexBuffers cmd 0 (V.singleton res.porWireVbo.gbBuffer) (V.singleton 0)
        Vk.cmdDraw cmd (fromIntegral (length wireVerts)) 1 0 0
      when (opts.uroShowHud && not (null hudLines)) $ do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS res.porHudPipeline
        Vk.cmdBindDescriptorSets
          cmd
          Vk.PIPELINE_BIND_POINT_GRAPHICS
          res.porHudPipeLayout
          0
          (V.singleton res.porHudSet)
          V.empty
        with mat4Identity $ \mPtr ->
          Vk.cmdPushConstants
            cmd
            res.porHudPipeLayout
            (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
            0
            64
            (castPtr mPtr)
        withArray [1.0 :: Float, 1.0, 1.0, 1.0, 0.0, 0.02, 1.0 / fromIntegral hudW, 1.0 / fromIntegral hudH] $ \pPtr ->
          Vk.cmdPushConstants
            cmd
            res.porHudPipeLayout
            (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
            64
            32
            (castPtr pPtr)
        Vk.cmdBindVertexBuffers cmd 0 (V.singleton res.porHudVbo.gbBuffer) (V.singleton 0)
        Vk.cmdDraw cmd 6 1 0 0
      Vk13.cmdEndRendering cmd
      barrierColor2
        cmd
        ldrFinal.giImage
        Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
        Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
        Vk13.ACCESS_2_SHADER_READ_BIT
        Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
    else
      barrierColor2
        cmd
        ldrFinal.giImage
        Vk.IMAGE_LAYOUT_GENERAL
        Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
        Vk13.ACCESS_2_SHADER_READ_BIT
        Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT

recordPresentSrgb ::
  Vk.CommandBuffer -> ParticlesOverlayResources -> GpuImage -> FullGfxOutput -> IO ()
recordPresentSrgb _cmd _res _ldrFinal FullGfxHeadless = pure ()
recordPresentSrgb cmd res _ldrFinal (FullGfxSwapchain scImg scView isSrgb) = do
  let ext = Vk.Extent2D res.porDispW res.porDispH
      cAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = scView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_DONT_CARE
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
  cmdImageBarrier2Ex
    cmd
    scImg
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
  Vk13.cmdBeginRendering
    cmd
    ( zero
        { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
        , Vk13.layerCount = 1
        , Vk13.colorAttachments = V.singleton cAtt
        }
    )
  Vk.cmdSetViewport
    cmd
    0
    (V.singleton (Vk.Viewport 0 0 (fromIntegral res.porDispW) (fromIntegral res.porDispH) 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS res.porPresentPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_GRAPHICS
    res.porPresentPipeLayout
    0
    (V.singleton res.porPresentSet)
    V.empty
  withArray [if isSrgb then 1 :: Word32 else 0, 0, 0, 0] $ \ptr ->
    Vk.cmdPushConstants
      cmd
      res.porPresentPipeLayout
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      0
      16
      (castPtr ptr)
  Vk.cmdDraw cmd 3 1 0 0
  Vk13.cmdEndRendering cmd
  cmdImageBarrier2Ex
    cmd
    scImg
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_PRESENT_SRC_KHR
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_BOTTOM_OF_PIPE_BIT
    zero
