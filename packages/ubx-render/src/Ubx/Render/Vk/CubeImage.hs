{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | 6-layer `CUBE_COMPATIBLE` GPU image with dual `CUBE` and `TYPE_2D_ARRAY(6)` views (`Phase 7-C`).
module Ubx.Render.Vk.CubeImage
  ( CubeImage (..)
  , f32ToF16
  , createCubeImage
  , uploadProceduralSkyCube
  , destroyCubeImage
  )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString.Unsafe (unsafePackCStringLen)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word16, Word32)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (castPtr)
import GHC.Float (castFloatToWord32)
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Ubx.Render.Vk.GBufferTargets (oneShotGb)
import Ubx.Render.Vk.Resources (GpuBuffer (..), createBuffer, destroyBuffer, uploadBufferBytes)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data CubeImage = CubeImage
  { ciImage :: !Vk.Image
  , ciMemory :: !Vk.DeviceMemory
  , ciCubeView :: !Vk.ImageView
  , ciArrayView :: !Vk.ImageView
  , ciSize :: !Word32
  }

f32ToF16 :: Float -> Word16
f32ToF16 x =
  let bits = castFloatToWord32 x
      sign = fromIntegral ((bits `shiftR` 16) .&. 0x8000) :: Word16
      exp32 = fromIntegral ((bits `shiftR` 23) .&. 0xFF) :: Int
      mant = bits .&. 0x007FFFFF
      exp16 = exp32 - 127 + 15
   in if exp32 == 0xFF
        then sign .|. 0x7C00 .|. (if mant /= 0 then 1 else 0)
        else
          if exp16 >= 31
            then sign .|. 0x7BFF
            else
              if exp16 <= 0
                then sign
                else sign .|. (fromIntegral exp16 `shiftL` 10) .|. fromIntegral (mant `shiftR` 13)

createCubeImage :: VkContext -> Word32 -> Vk.ImageUsageFlags -> IO CubeImage
createCubeImage ctx rawSize usage = do
  let dev = ctx.vcDevice
      sz = max 1 rawSize
      info :: Vk.ImageCreateInfo '[]
      info =
        zero
          { Vk.flags = Vk.IMAGE_CREATE_CUBE_COMPATIBLE_BIT
          , Vk.imageType = Vk.IMAGE_TYPE_2D
          , Vk.format = Vk.FORMAT_R16G16B16A16_SFLOAT
          , Vk.extent = Vk.Extent3D sz sz 1
          , Vk.mipLevels = 1
          , Vk.arrayLayers = 6
          , Vk.samples = Vk.SAMPLE_COUNT_1_BIT
          , Vk.tiling = Vk.IMAGE_TILING_OPTIMAL
          , Vk.usage = usage
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          , Vk.initialLayout = Vk.IMAGE_LAYOUT_UNDEFINED
          }
  img <- Vk.createImage dev info Nothing
  req <- Vk.getImageMemoryRequirements dev img
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  mem <-
    Vk.allocateMemory dev (zero {Vk.allocationSize = req.size, Vk.memoryTypeIndex = memType}) Nothing
  Vk.bindImageMemory dev img mem 0
  let rng =
        zero
          { Vk.aspectMask = Vk.IMAGE_ASPECT_COLOR_BIT
          , Vk.baseMipLevel = 0
          , Vk.levelCount = 1
          , Vk.baseArrayLayer = 0
          , Vk.layerCount = 6
          }
      mkView vTy =
        Vk.createImageView
          dev
          ( zero
              { Vk.image = img
              , Vk.viewType = vTy
              , Vk.format = Vk.FORMAT_R16G16B16A16_SFLOAT
              , Vk.subresourceRange = rng
              }
          )
          Nothing
  cubeView <- mkView Vk.IMAGE_VIEW_TYPE_CUBE
  arrView <- mkView Vk.IMAGE_VIEW_TYPE_2D_ARRAY
  pure (CubeImage img mem cubeView arrView sz)

faceUvToDir :: Int -> Float -> Float -> (Float, Float, Float)
faceUvToDir face u v =
  let (x, y, z) = case face of
        0 -> (1.0, -v, -u)
        1 -> (-1.0, -v, u)
        2 -> (u, 1.0, v)
        3 -> (u, -1.0, -v)
        4 -> (u, -v, 1.0)
        _ -> (-u, -v, -1.0)
      l = max 1.0e-6 (sqrt (x * x + y * y + z * z))
   in (x / l, y / l, z / l)

uploadProceduralSkyCube :: VkContext -> CubeImage -> Bool -> IO ()
uploadProceduralSkyCube ctx cube twilight = do
  let s = fromIntegral cube.ciSize :: Int
      sf = fromIntegral s :: Float
      samplePx face y x =
        let u = ((fromIntegral x + 0.5) / sf) * 2.0 - 1.0
            v = ((fromIntegral y + 0.5) / sf) * 2.0 - 1.0
            (dx, dy, dz) = faceUvToDir face u v
            up = max (-1.0) (min 1.0 dy)
            (r, g, b) =
              if twilight
                then
                  let horizon = (1.0 - abs up) ** 2.6
                   in if up < 0.0
                        then (0.06, 0.05, 0.08)
                        else (0.08 + horizon * 0.85, 0.12 + horizon * 0.34, 0.28 + horizon * 0.14)
                else
                  let t = max 0.0 up
                      sunDot = max 0.0 (dx * 0.45 + dy * 0.78 + dz * 0.42)
                      glow = (sunDot ** 16.0) * 1.1
                   in if up < 0.0
                        then (0.16, 0.15, 0.14)
                        else
                          ( 0.48 * (1.0 - t) + 0.18 * t + glow
                          , 0.62 * (1.0 - t) + 0.38 * t + glow * 0.9
                          , 0.78 * (1.0 - t) + 0.85 * t + glow * 0.7
                          )
         in [f32ToF16 r, f32ToF16 g, f32ToF16 b, f32ToF16 1.0]
      vals = [w | face <- [0 .. 5], y <- [0 .. s - 1], x <- [0 .. s - 1], w <- samplePx face y x]
      byteLen = VS.length (VS.fromList vals) * 2
  stage <-
    createBuffer
      ctx
      (fromIntegral byteLen)
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  withArray vals $ \ptr -> do
    bs <- unsafePackCStringLen (castPtr ptr, byteLen)
    uploadBufferBytes ctx stage bs
  let faceBytes = fromIntegral (s * s * 8) :: Vk.DeviceSize
      regions =
        V.fromList
          [ Vk.BufferImageCopy
              (fromIntegral face * faceBytes)
              0
              0
              (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 face 1)
              (Vk.Offset3D 0 0 0)
              (Vk.Extent3D cube.ciSize cube.ciSize 1)
          | face <- [0 .. 5 :: Word32]
          ]
  oneShotGb ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      cube.ciImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      6
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk.cmdCopyBufferToImage cmd stage.gbBuffer cube.ciImage Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL regions
    cmdImageBarrier2Ex
      cmd
      cube.ciImage
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      6
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  destroyBuffer ctx stage

destroyCubeImage :: VkContext -> CubeImage -> IO ()
destroyCubeImage ctx c = do
  let dev = ctx.vcDevice
  Vk.destroyImageView dev c.ciArrayView Nothing
  Vk.destroyImageView dev c.ciCubeView Nothing
  Vk.destroyImage dev c.ciImage Nothing
  Vk.freeMemory dev c.ciMemory Nothing
