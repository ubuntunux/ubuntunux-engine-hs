{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Sprite vertex/push-constant helpers, pyro flipbook atlas, and FreeType2 Korean font sheet
-- uploader shared by `Ubx.Render.Vk.GraphExec` (`Phase 7-C`).
module Ubx.Render.Vk.GraphAssets
  ( SpriteVert (..)
  , SpritePC (..)
  , GlyphUvMap
  , orthoPx
  , quadVerts
  , buildTextQuads
  , uploadRgbaTex
  , buildPyroFlipbookAtlas
  , packFontAtlasSheet
  , oneShotCmd
  )
where

import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (..))
import Ubx.Core.Math (Mat4 (..), Vec4 (..))
import Ubx.Render.Font (FontAtlas (..), GlyphBitmap (..))
import Ubx.Render.Vk.Context (VkContext (..), cmdImageBarrier2)
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , uploadBufferBytes
  )
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

type GlyphUvMap = Map Char (Float, Float, Float, Float, Int, Int, Int)

data SpriteVert = SpriteVert !Float !Float !Float !Float !Float !Float !Float !Float !Float

instance Storable SpriteVert where
  sizeOf _ = 36
  alignment _ = 4
  peek _ = fail "SpriteVert peek unused"
  poke ptr (SpriteVert x y z u v r g b a) = do
    let p = castPtr ptr :: Ptr Float
    pokeElemOff p 0 x >> pokeElemOff p 1 y >> pokeElemOff p 2 z
    pokeElemOff p 3 u >> pokeElemOff p 4 v
    pokeElemOff p 5 r >> pokeElemOff p 6 g >> pokeElemOff p 7 b >> pokeElemOff p 8 a

data SpritePC = SpritePC !Mat4 !Vec4 !Vec4

instance Storable SpritePC where
  sizeOf _ = 96
  alignment _ = 4
  peek _ = fail "SpritePC peek unused"
  poke ptr (SpritePC m t s) = do
    poke (castPtr ptr) m
    pokeByteOff ptr 64 t
    pokeByteOff ptr 80 s

orthoPx :: Word32 -> Word32 -> Mat4
orthoPx w h =
  let fw = fromIntegral (max 1 w) :: Float
      fh = fromIntegral (max 1 h) :: Float
   in Mat4 (Vec4 (2 / fw) 0 0 0) (Vec4 0 (2 / fh) 0 0) (Vec4 0 0 1 0) (Vec4 (-1) (-1) 0 1)

quadVerts ::
  Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Vec4 -> [SpriteVert]
quadVerts x0 y0 x1 y1 u0 v0 u1 v1 (Vec4 r g b a) =
  [ SpriteVert x0 y0 0 u0 v0 r g b a
  , SpriteVert x1 y0 0 u1 v0 r g b a
  , SpriteVert x1 y1 0 u1 v1 r g b a
  , SpriteVert x0 y0 0 u0 v0 r g b a
  , SpriteVert x1 y1 0 u1 v1 r g b a
  , SpriteVert x0 y1 0 u0 v1 r g b a
  ]

buildTextQuads :: GlyphUvMap -> Float -> Float -> Vec4 -> Text -> [SpriteVert]
buildTextQuads uvMap startX y col txt = go startX (T.unpack txt) []
 where
  go _ [] acc = acc
  go cx (c : cs) acc =
    case Map.lookup c uvMap of
      Nothing -> go (cx + 8) cs acc
      Just (u0, v0, u1, v1, gw, gh, adv) ->
        let qs = quadVerts cx y (cx + fromIntegral gw) (y + fromIntegral gh) u0 v0 u1 v1 col
         in go (cx + fromIntegral (max 4 adv)) cs (qs <> acc)

oneShotCmd :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
oneShotCmd ctx act = do
  let alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers ctx.vcDevice alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  act cmd
  Vk.endCommandBuffer cmd
  f <- Vk.createFence ctx.vcDevice zero Nothing
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) f
  _ <- Vk.waitForFences ctx.vcDevice (V.singleton f) True maxBound
  Vk.destroyFence ctx.vcDevice f Nothing
  Vk.freeCommandBuffers ctx.vcDevice ctx.vcCommandPool cmds

uploadRgbaTex :: VkContext -> Word32 -> Word32 -> VS.Vector Word8 -> IO GpuImage
uploadRgbaTex ctx w h vec = do
  img <-
    createImage2D
      ctx
      w
      h
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  let bytes = BS.pack (VS.toList vec)
  st <-
    createBuffer
      ctx
      (fromIntegral (max 4 (BS.length bytes)))
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  uploadBufferBytes ctx st bytes
  oneShotCmd ctx $ \cmd -> do
    cmdImageBarrier2
      cmd
      img.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    let reg =
          Vk.BufferImageCopy
            0
            0
            0
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D w h 1)
    Vk.cmdCopyBufferToImage
      cmd
      st.gbBuffer
      img.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (V.singleton reg)
    cmdImageBarrier2
      cmd
      img.giImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  destroyBuffer ctx st
  pure img

buildPyroFlipbookAtlas :: (Word32, Word32, VS.Vector Word8)
buildPyroFlipbookAtlas =
  let (w, h, cell) = (256, 256, 64)
      vec = VS.generate (w * h * 4) $ \i ->
        let p = i `div` 4
            ch = i `mod` 4
            x = p `mod` w
            y = p `div` w
            cel = (y `div` cell) * 4 + (x `div` cell)
            lx = (fromIntegral (x `mod` cell) / 63.0) * 2.0 - 1.0 :: Float
            ly = (fromIntegral (y `mod` cell) / 63.0) * 2.0 - 1.0 :: Float
            rad = sqrt (lx * lx + ly * ly)
            t = fromIntegral cel / 15.0 :: Float
            outerR = 0.25 + t * 0.65
            smoke = max 0.0 (1.0 - max 0.0 (rad - outerR * 0.55) / max 0.15 (outerR * 0.55))
            heat = max 0.0 (1.0 - rad / max 0.15 (outerR * 0.85)) * (1.0 - t * 0.65)
            alpha = if rad < outerR then min 1.0 (smoke * (1.0 - t * 0.55) * 1.4) else 0.0
         in case ch of
              0 -> min 255 (round ((heat * 255.0 + (1.0 - heat) * 65.0) :: Float)) :: Word8
              1 -> min 255 (round ((heat * 175.0 + (1.0 - heat) * 52.0) :: Float)) :: Word8
              2 -> min 255 (round ((heat * 48.0 + (1.0 - heat) * 44.0) :: Float)) :: Word8
              _ -> min 255 (round (alpha * 255.0)) :: Word8
   in (fromIntegral w, fromIntegral h, vec)

packFontAtlasSheet :: FontAtlas -> IO (Word32, Word32, VS.Vector Word8, GlyphUvMap)
packFontAtlasSheet atlas = do
  let (w, h) = (512, 512)
  buf <- VSM.replicate (w * h * 4) 0
  mapM_
    ( \idx -> do
        let o = ((idx `div` 8) * w + (idx `mod` 8)) * 4
        VSM.write buf o 255
          >> VSM.write buf (o + 1) 255
          >> VSM.write buf (o + 2) 255
          >> VSM.write buf (o + 3) 255
    )
    [0 .. 63]
  let go _ _ [] acc = pure acc
      go cx cy ((c, g) : gs) acc =
        let gw = g.gbWidth
            gh = g.gbHeight
            (nx, ny) = if cx + gw + 2 >= w then (2, cy + 36) else (cx, cy)
         in if gw <= 0 || gh <= 0 || ny + gh + 2 >= h
              then go nx ny gs acc
              else do
                mapM_
                  ( \(gy, gx) -> do
                      let a = g.gbAlpha VS.! (gy * gw + gx)
                          o = ((ny + gy) * w + (nx + gx)) * 4
                      VSM.write buf o 255
                      VSM.write buf (o + 1) 255
                      VSM.write buf (o + 2) 255
                      VSM.write buf (o + 3) a
                  )
                  [(gy, gx) | gy <- [0 .. gh - 1], gx <- [0 .. gw - 1]]
                let uv =
                      ( fromIntegral nx / fromIntegral w
                      , fromIntegral ny / fromIntegral h
                      , fromIntegral (nx + gw) / fromIntegral w
                      , fromIntegral (ny + gh) / fromIntegral h
                      , gw
                      , gh
                      , g.gbAdvance
                      )
                go (nx + gw + 2) ny gs (Map.insert c uv acc)
  uvMap <- go 12 2 (Map.toList atlas.faGlyphs) Map.empty
  vec <- VS.unsafeFreeze buf
  pure (fromIntegral w, fromIntegral h, vec, uvMap)
