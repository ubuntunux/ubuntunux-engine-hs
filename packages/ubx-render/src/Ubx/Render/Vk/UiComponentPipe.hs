{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Vulkan 1.3 componentized UI renderer consuming shared `ui_component.slang`
-- (rounded SDF, borders, clip rects, solid/textured/9-slice, Korean modal labels).
module Ubx.Render.Vk.UiComponentPipe
  ( StyledUiQuadGpu (..)
  , UiComponentPipe (..)
  , createUiComponentPipe
  , recordUiComponents
  , destroyUiComponentPipe
  )
where

import Control.Monad (forM_, when)
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4 (..), Vec2 (..), Vec3 (..), Vec4 (..))
import Ubx.Render.Font (FontAtlas (..), GlyphBitmap (..))
import Ubx.Render.Passes.UiOverlay (HudTextLabel (..))
import Ubx.Render.Types (ShaderBinaryPair (..))
import Ubx.Render.Vk.CelestialAssets (uploadImage2DBytes)
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data StyledUiQuadGpu = StyledUiQuadGpu
  { suqgRectXywh :: !(Float, Float, Float, Float)
  , suqgClipXyxy :: !(Float, Float, Float, Float)
  , suqgSliceLrtb :: !(Float, Float, Float, Float)
  , suqgUvRect :: !(Float, Float, Float, Float)
  , suqgColorRgba :: !(Float, Float, Float, Float)
  , suqgCornerRadiusPx :: !Float
  , suqgBorderWidthPx :: !Float
  , suqgMode :: !Word32
  , suqgLayer :: !Int
  }
  deriving stock (Eq, Show)

data UiVert = UiVert !Vec3 !Vec2 !Vec4

instance Storable UiVert where
  sizeOf _ = 36
  alignment _ = 4
  peek p =
    UiVert
      <$> (Vec3 <$> peekByteOff p 0 <*> peekByteOff p 4 <*> peekByteOff p 8)
      <*> (Vec2 <$> peekByteOff p 12 <*> peekByteOff p 16)
      <*> (Vec4 <$> peekByteOff p 20 <*> peekByteOff p 24 <*> peekByteOff p 28 <*> peekByteOff p 32)
  poke p (UiVert pos uv col) = do
    pokeByteOff p 0 pos.v3x
    pokeByteOff p 4 pos.v3y
    pokeByteOff p 8 pos.v3z
    pokeByteOff p 12 uv.v2x
    pokeByteOff p 16 uv.v2y
    pokeByteOff p 20 col.v4x
    pokeByteOff p 24 col.v4y
    pokeByteOff p 28 col.v4z
    pokeByteOff p 32 col.v4w

data UiPc = UiPc
  { upcOrtho :: !Mat4
  , upcClipRect :: !Vec4
  , upcWidgetRect :: !Vec4
  , upcSliceBorder :: !Vec4
  , upcStyleParams :: !Vec4
  }

instance Storable UiPc where
  sizeOf _ = 128
  alignment _ = 4
  peek p =
    UiPc
      <$> peekByteOff p 0
      <*> peekByteOff p 64
      <*> peekByteOff p 80
      <*> peekByteOff p 96
      <*> peekByteOff p 112
  poke p u = do
    pokeByteOff p 0 u.upcOrtho
    pokeByteOff p 64 u.upcClipRect
    pokeByteOff p 80 u.upcWidgetRect
    pokeByteOff p 96 u.upcSliceBorder
    pokeByteOff p 112 u.upcStyleParams

data UiComponentPipe = UiComponentPipe
  { ucpPool :: !Vk.DescriptorPool
  , ucpDsl :: !Vk.DescriptorSetLayout
  , ucpWhiteSet :: !Vk.DescriptorSet
  , ucpTextSet :: !Vk.DescriptorSet
  , ucpSampler :: !Vk.Sampler
  , ucpWhiteTex :: !GpuImage
  , ucpTextImg :: !GpuImage
  , ucpTextStaging :: !GpuBuffer
  , ucpVertBuf :: !GpuBuffer
  , ucpPipeLayout :: !Vk.PipelineLayout
  , ucpPipeline :: !Vk.Pipeline
  , ucpLastLabels :: !(IORef [HudTextLabel])
  , ucpDispW :: !Word32
  , ucpDispH :: !Word32
  }

maxUiQuads :: Int
maxUiQuads = 256

orthoScreenVk :: Float -> Float -> Mat4
orthoScreenVk w h =
  Mat4
    (Vec4 (2.0 / max 1.0 w) 0 0 0)
    (Vec4 0 (2.0 / max 1.0 h) 0 0)
    (Vec4 0 0 1 0)
    (Vec4 (-1.0) (-1.0) 0 1.0)

writeDescImg :: Vk.Device -> Vk.DescriptorSet -> Vk.Sampler -> Vk.ImageView -> IO ()
writeDescImg dev ds smp iv = do
  let info = Vk.DescriptorImageInfo smp iv Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      wr :: Vk.WriteDescriptorSet '[]
      wr =
        zero
          { Vk.dstSet = ds
          , Vk.dstBinding = 0
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo = V.singleton info
          }
  Vk.updateDescriptorSets dev (V.singleton (SomeStruct wr)) V.empty

createUiComponentPipe ::
  VkContext ->
  ShaderBinaryPair ->
  Word32 ->
  Word32 ->
  IO UiComponentPipe
createUiComponentPipe ctx sp dispW dispH = do
  let dev = ctx.vcDevice
      hv = Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT
      tSmp = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
      tw = max 1 dispW
      th = max 1 dispH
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
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 4
          , Vk.poolSizes = V.singleton (Vk.DescriptorPoolSize tSmp 4)
          }
      )
      Nothing
  let b0 =
        zero
          { Vk.binding = 0
          , Vk.descriptorType = tSmp
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_FRAGMENT_BIT
          }
  dsl <- Vk.createDescriptorSetLayout dev (zero {Vk.bindings = V.singleton b0}) Nothing
  sets <-
    Vk.allocateDescriptorSets
      dev
      (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.fromList [dsl, dsl]})
  let whiteSet = sets V.! 0
      textSet = sets V.! 1
  whiteTex <- uploadImage2DBytes ctx 1 1 Vk.FORMAT_R8G8B8A8_UNORM (BS.pack [255, 255, 255, 255])
  textImg <-
    createImage2D
      ctx
      tw
      th
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  textStaging <-
    createBuffer ctx (fromIntegral tw * fromIntegral th * 4) Vk.BUFFER_USAGE_TRANSFER_SRC_BIT hv
  vertBuf <-
    createBuffer ctx (fromIntegral (maxUiQuads * 6 * 36)) Vk.BUFFER_USAGE_VERTEX_BUFFER_BIT hv
  writeDescImg dev whiteSet smp whiteTex.giView
  writeDescImg dev textSet smp textImg.giView
  let pushRange =
        Vk.PushConstantRange (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT) 0 128
  pl <-
    Vk.createPipelineLayout
      dev
      (zero {Vk.setLayouts = V.singleton dsl, Vk.pushConstantRanges = V.singleton pushRange})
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
      vBind = Vk.VertexInputBindingDescription 0 36 Vk.VERTEX_INPUT_RATE_VERTEX
      vAttrs =
        V.fromList
          [ Vk.VertexInputAttributeDescription 0 0 Vk.FORMAT_R32G32B32_SFLOAT 0
          , Vk.VertexInputAttributeDescription 1 0 Vk.FORMAT_R32G32_SFLOAT 12
          , Vk.VertexInputAttributeDescription 2 0 Vk.FORMAT_R32G32B32A32_SFLOAT 20
          ]
      vertIn :: Vk.PipelineVertexInputStateCreateInfo '[]
      vertIn = zero {Vk.vertexBindingDescriptions = V.singleton vBind, Vk.vertexAttributeDescriptions = vAttrs}
      ia :: Vk.PipelineInputAssemblyStateCreateInfo
      ia = zero {Vk.topology = Vk.PRIMITIVE_TOPOLOGY_TRIANGLE_LIST}
      vpSt :: Vk.PipelineViewportStateCreateInfo '[]
      vpSt = zero {Vk.viewportCount = 1, Vk.scissorCount = 1}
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
      ds = zero {Vk.depthTestEnable = False, Vk.depthWriteEnable = False}
      cbAtt =
        zero
          { Vk.blendEnable = True
          , Vk.srcColorBlendFactor = Vk.BLEND_FACTOR_SRC_ALPHA
          , Vk.dstColorBlendFactor = Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
          , Vk.colorBlendOp = Vk.BLEND_OP_ADD
          , Vk.srcAlphaBlendFactor = Vk.BLEND_FACTOR_ONE
          , Vk.dstAlphaBlendFactor = Vk.BLEND_FACTOR_ONE_MINUS_SRC_ALPHA
          , Vk.alphaBlendOp = Vk.BLEND_OP_ADD
          , Vk.colorWriteMask =
              Vk.COLOR_COMPONENT_R_BIT
                .|. Vk.COLOR_COMPONENT_G_BIT
                .|. Vk.COLOR_COMPONENT_B_BIT
                .|. Vk.COLOR_COMPONENT_A_BIT
          }
      cb :: Vk.PipelineColorBlendStateCreateInfo '[]
      cb = zero {Vk.attachments = V.singleton cbAtt}
      dyn :: Vk.PipelineDynamicStateCreateInfo
      dyn = zero {Vk.dynamicStates = V.fromList [Vk.DYNAMIC_STATE_VIEWPORT, Vk.DYNAMIC_STATE_SCISSOR]}
      rend :: Vk13.PipelineRenderingCreateInfo
      rend = zero {Vk13.colorAttachmentFormats = V.singleton Vk.FORMAT_R8G8B8A8_UNORM}
      gpInfo =
        ( zero
            { Vk.stages = V.fromList [SomeStruct vsSt, SomeStruct fsSt]
            , Vk.vertexInputState = Just (SomeStruct vertIn)
            , Vk.inputAssemblyState = Just ia
            , Vk.viewportState = Just (SomeStruct vpSt)
            , Vk.rasterizationState = Just (SomeStruct rast)
            , Vk.multisampleState = Just (SomeStruct ms)
            , Vk.depthStencilState = Just ds
            , Vk.colorBlendState = Just (SomeStruct cb)
            , Vk.dynamicState = Just dyn
            , Vk.layout = pl
            } ::
            Vk.GraphicsPipelineCreateInfo '[]
        )
          ::& rend
            :& ()
  (_, pipes) <- Vk.createGraphicsPipelines dev zero (V.singleton (SomeStruct gpInfo)) Nothing
  Vk.destroyShaderModule dev vsMod Nothing
  Vk.destroyShaderModule dev fsMod Nothing
  lastLbl <- newIORef []
  pure $
    UiComponentPipe
      pool
      dsl
      whiteSet
      textSet
      smp
      whiteTex
      textImg
      textStaging
      vertBuf
      pl
      (V.head pipes)
      lastLbl
      tw
      th

rasterLabelsRgba :: FontAtlas -> Word32 -> Word32 -> [HudTextLabel] -> IO (VS.Vector Word8)
rasterLabelsRgba atlas w0 h0 labels = do
  let w = fromIntegral w0 :: Int
      h = fromIntegral h0 :: Int
  buf <- VSM.replicate (w * h * 4) 0
  let drawLabel lbl = do
        let Vec4 cr cg cb ca = lbl.htlColorRgba
            fr = round (max 0 (min 1 cr) * 255) :: Word8
            fg = round (max 0 (min 1 cg) * 255) :: Word8
            fb = round (max 0 (min 1 cb) * 255) :: Word8
            baseX = round lbl.htlX :: Int
            baseY = round lbl.htlY :: Int
            go _ [] = pure ()
            go curX (c : cs) = case Map.lookup c atlas.faGlyphs of
              Nothing -> go (curX + 7) cs
              Just g -> do
                let x0 = curX + g.gbBearingX
                    y0 = baseY - g.gbBearingY + atlas.faPixelHeight
                    gw = max 1 g.gbWidth
                forM_ [0 .. VS.length g.gbAlpha - 1] $ \idx -> do
                  let a = g.gbAlpha VS.! idx
                      px = x0 + (idx `mod` gw)
                      py = y0 + (idx `div` gw)
                  when (a > 8 && px >= 0 && px < w && py >= 0 && py < h) $ do
                    let o = (py * w + px) * 4
                        af = (fromIntegral a / 255.0) * max 0 (min 1 ca) :: Float
                        aOut = min 255 (round (af * 255.0) :: Int)
                    VSM.write buf o fr
                    VSM.write buf (o + 1) fg
                    VSM.write buf (o + 2) fb
                    VSM.write buf (o + 3) (fromIntegral aOut)
                go (curX + g.gbAdvance) cs
        go baseX (T.unpack lbl.htlText)
  mapM_ drawLabel labels
  VS.unsafeFreeze buf

quadVerts :: StyledUiQuadGpu -> [UiVert]
quadVerts q =
  let (x, y, w, h) = q.suqgRectXywh
      (u0, v0, u1, v1) = q.suqgUvRect
      (r, g, b, a) = q.suqgColorRgba
      c = Vec4 r g b a
      p00 = Vec3 x y 0
      p10 = Vec3 (x + w) y 0
      p11 = Vec3 (x + w) (y + h) 0
      p01 = Vec3 x (y + h) 0
   in [ UiVert p00 (Vec2 u0 v0) c
      , UiVert p10 (Vec2 u1 v0) c
      , UiVert p11 (Vec2 u1 v1) c
      , UiVert p00 (Vec2 u0 v0) c
      , UiVert p11 (Vec2 u1 v1) c
      , UiVert p01 (Vec2 u0 v1) c
      ]

recordUiComponents ::
  VkContext ->
  Vk.CommandBuffer ->
  UiComponentPipe ->
  FontAtlas ->
  GpuImage ->
  [StyledUiQuadGpu] ->
  [HudTextLabel] ->
  IO ()
recordUiComponents ctx cmd pipe atlas ldrTarget quads labels =
  when (not (null quads) || not (null labels)) $ do
    let dev = ctx.vcDevice
        dw = pipe.ucpDispW
        dh = pipe.ucpDispH
        dwF = fromIntegral dw :: Float
        dhF = fromIntegral dh :: Float
        clippedQuads = take (maxUiQuads - 1) quads
        hasLabels = not (null labels)
    when hasLabels $ do
      prev <- readIORef pipe.ucpLastLabels
      when (prev /= labels) $ do
        writeIORef pipe.ucpLastLabels labels
        rgba <- rasterLabelsRgba atlas dw dh labels
        let byteLen = VS.length rgba
        ptr <- Vk.mapMemory dev pipe.ucpTextStaging.gbMemory 0 (fromIntegral byteLen) zero
        VS.unsafeWith rgba $ \src -> copyBytes (castPtr ptr) src byteLen
        Vk.unmapMemory dev pipe.ucpTextStaging.gbMemory
        cmdImageBarrier2Ex
          cmd
          pipe.ucpTextImg.giImage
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
        let region =
              Vk.BufferImageCopy
                0
                0
                0
                (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                (Vk.Offset3D 0 0 0)
                (Vk.Extent3D dw dh 1)
        Vk.cmdCopyBufferToImage
          cmd
          pipe.ucpTextStaging.gbBuffer
          pipe.ucpTextImg.giImage
          Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
          (V.singleton region)
        cmdImageBarrier2Ex
          cmd
          pipe.ucpTextImg.giImage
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
    let labelQuad =
          StyledUiQuadGpu
            (0, 0, dwF, dhF)
            (0, 0, 0, 0)
            (0, 0, 0, 0)
            (0, 0, 1, 1)
            (1, 1, 1, 1)
            0
            0
            1
            1000
        allVerts = concatMap quadVerts clippedQuads <> concat [quadVerts labelQuad | hasLabels]
    vPtr <- Vk.mapMemory dev pipe.ucpVertBuf.gbMemory 0 pipe.ucpVertBuf.gbSize zero
    pokeArray (castPtr vPtr) allVerts
    Vk.unmapMemory dev pipe.ucpVertBuf.gbMemory

    cmdImageBarrier2Ex
      cmd
      ldrTarget.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      1
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)

    let ext = Vk.Extent2D dw dh
        cAtt =
          SomeStruct
            ( zero
                { Vk13.imageView = ldrTarget.giView
                , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
                , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                } ::
                Vk13.RenderingAttachmentInfo '[]
            )
    Vk13.cmdBeginRendering
      cmd
      ( zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton cAtt
          }
      )
    Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 dwF dhF 0 1))
    Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe.ucpPipeline
    Vk.cmdBindVertexBuffers cmd 0 (V.singleton pipe.ucpVertBuf.gbBuffer) (V.singleton 0)
    Vk.cmdBindDescriptorSets
      cmd
      Vk.PIPELINE_BIND_POINT_GRAPHICS
      pipe.ucpPipeLayout
      0
      (V.singleton pipe.ucpWhiteSet)
      V.empty
    let ortho = orthoScreenVk dwF dhF
        pushDraw q vOff = do
          let (cx0, cy0, cx1, cy1) = q.suqgClipXyxy
              (rx, ry, rw, rh) = q.suqgRectXywh
              (sl, sr, st, sb) = q.suqgSliceLrtb
              pc =
                UiPc
                  ortho
                  (Vec4 cx0 cy0 cx1 cy1)
                  (Vec4 rx ry rw rh)
                  (Vec4 sl sr st sb)
                  (Vec4 q.suqgCornerRadiusPx q.suqgBorderWidthPx (fromIntegral q.suqgMode) 1.0)
          with pc $ \p ->
            Vk.cmdPushConstants
              cmd
              pipe.ucpPipeLayout
              (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
              0
              128
              (castPtr p)
          Vk.cmdDraw cmd 6 1 vOff 0
    forM_ (zip [0 :: Word32 ..] clippedQuads) $ \(i, q) ->
      pushDraw q (i * 6)
    when hasLabels $ do
      Vk.cmdBindDescriptorSets
        cmd
        Vk.PIPELINE_BIND_POINT_GRAPHICS
        pipe.ucpPipeLayout
        0
        (V.singleton pipe.ucpTextSet)
        V.empty
      pushDraw labelQuad (fromIntegral (length clippedQuads * 6))
    Vk13.cmdEndRendering cmd

    cmdImageBarrier2Ex
      cmd
      ldrTarget.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      1
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      (Vk13.ACCESS_2_SHADER_READ_BIT .|. Vk13.ACCESS_2_SHADER_WRITE_BIT)

destroyUiComponentPipe :: VkContext -> UiComponentPipe -> IO ()
destroyUiComponentPipe ctx p = do
  let dev = ctx.vcDevice
  Vk.destroyPipeline dev p.ucpPipeline Nothing
  Vk.destroyPipelineLayout dev p.ucpPipeLayout Nothing
  destroyBuffer ctx p.ucpVertBuf
  destroyBuffer ctx p.ucpTextStaging
  destroyImage ctx p.ucpTextImg
  destroyImage ctx p.ucpWhiteTex
  Vk.destroyDescriptorSetLayout dev p.ucpDsl Nothing
  Vk.destroyDescriptorPool dev p.ucpPool Nothing
  Vk.destroySampler dev p.ucpSampler Nothing
