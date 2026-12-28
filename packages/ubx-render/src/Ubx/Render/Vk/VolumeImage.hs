{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | `TYPE_3D` `R16G16B16A16_SFLOAT` GPU volume image helper + ACES Z-slice PNG decoder (`Phase 7-D`).
module Ubx.Render.Vk.VolumeImage
  ( GpuImage3D (..)
  , createImage3D
  , destroyImage3D
  , readbackVolumeSliceRaw
  , readbackVolumeSliceRgba8
  , decodeRgba16fToSrgbRgba8
  )
where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Vector qualified as V
import Data.Word (Word16, Word32, Word8)
import Foreign.Ptr (castPtr)
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Ubx.Render.Vk.GBufferTargets (f16ToF32, oneShotGb)
import Ubx.Render.Vk.Resources (GpuBuffer (..), createBuffer, destroyBuffer)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data GpuImage3D = GpuImage3D
  { gi3Image :: !Vk.Image
  , gi3Memory :: !Vk.DeviceMemory
  , gi3View :: !Vk.ImageView
  , gi3Width :: !Word32
  , gi3Height :: !Word32
  , gi3Depth :: !Word32
  }

createImage3D ::
  VkContext -> Word32 -> Word32 -> Word32 -> Vk.Format -> Vk.ImageUsageFlags -> IO GpuImage3D
createImage3D ctx rawW rawH rawD fmt usage = do
  let dev = ctx.vcDevice
      w = max 1 rawW
      h = max 1 rawH
      d = max 1 rawD
      info :: Vk.ImageCreateInfo '[]
      info =
        zero
          { Vk.imageType = Vk.IMAGE_TYPE_3D
          , Vk.format = fmt
          , Vk.extent = Vk.Extent3D w h d
          , Vk.mipLevels = 1
          , Vk.arrayLayers = 1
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
  let vInfo :: Vk.ImageViewCreateInfo '[]
      vInfo =
        zero
          { Vk.image = img
          , Vk.viewType = Vk.IMAGE_VIEW_TYPE_3D
          , Vk.format = fmt
          , Vk.subresourceRange = Vk.ImageSubresourceRange Vk.IMAGE_ASPECT_COLOR_BIT 0 1 0 1
          }
  view <- Vk.createImageView dev vInfo Nothing
  pure (GpuImage3D img mem view w h d)

destroyImage3D :: VkContext -> GpuImage3D -> IO ()
destroyImage3D ctx g = do
  let dev = ctx.vcDevice
  Vk.destroyImageView dev g.gi3View Nothing
  Vk.destroyImage dev g.gi3Image Nothing
  Vk.freeMemory dev g.gi3Memory Nothing

readbackVolumeSliceRaw :: VkContext -> GpuImage3D -> Word32 -> Vk.ImageLayout -> IO ByteString
readbackVolumeSliceRaw ctx g rawZ srcLayout = do
  let z = min rawZ (if g.gi3Depth > 0 then g.gi3Depth - 1 else 0)
      byteLen = fromIntegral g.gi3Width * fromIntegral g.gi3Height * 8 :: Vk.DeviceSize
  buf <-
    createBuffer
      ctx
      byteLen
      Vk.BUFFER_USAGE_TRANSFER_DST_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  oneShotGb ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      g.gi3Image
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      1
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      srcLayout
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
      Vk13.ACCESS_2_MEMORY_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_READ_BIT
    let region =
          Vk.BufferImageCopy
            { Vk.bufferOffset = 0
            , Vk.bufferRowLength = 0
            , Vk.bufferImageHeight = 0
            , Vk.imageSubresource = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
            , Vk.imageOffset = Vk.Offset3D 0 0 (fromIntegral z)
            , Vk.imageExtent = Vk.Extent3D g.gi3Width g.gi3Height 1
            }
    Vk.cmdCopyImageToBuffer
      cmd
      g.gi3Image
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      buf.gbBuffer
      (V.singleton region)
    cmdImageBarrier2Ex
      cmd
      g.gi3Image
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      1
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
      srcLayout
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_READ_BIT
      Vk13.PIPELINE_STAGE_2_ALL_COMMANDS_BIT
      (Vk13.ACCESS_2_MEMORY_READ_BIT .|. Vk13.ACCESS_2_MEMORY_WRITE_BIT)
  let n = fromIntegral byteLen
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 byteLen zero
  bs <- BS.packCStringLen (castPtr ptr, n)
  Vk.unmapMemory ctx.vcDevice buf.gbMemory
  destroyBuffer ctx buf
  pure bs

readbackVolumeSliceRgba8 ::
  VkContext -> GpuImage3D -> Word32 -> Vk.ImageLayout -> Float -> IO ByteString
readbackVolumeSliceRgba8 ctx g zSlice srcLayout gain =
  flip decodeRgba16fToSrgbRgba8 gain <$> readbackVolumeSliceRaw ctx g zSlice srcLayout

acesToSrgb8 :: Float -> Word8
acesToSrgb8 x =
  let c = max 0.0 x
      m = max 0.0 (min 1.0 ((c * (2.51 * c + 0.03)) / (c * (2.43 * c + 0.59) + 0.14)))
      g = m ** (1.0 / 2.2)
   in round (max 0.0 (min 1.0 g) * 255.0)

readU16Le :: ByteString -> Int -> Word16
readU16Le bs i =
  fromIntegral (BS.index bs i) .|. (fromIntegral (BS.index bs (i + 1)) `shiftL` 8)

-- | Converts linear HDR `rgba16f` bytes (8B/pixel) to ACES-tonemapped opaque `rgba8` bytes (4B/pixel).
decodeRgba16fToSrgbRgba8 :: ByteString -> Float -> ByteString
decodeRgba16fToSrgbRgba8 raw gain =
  let pxCount = BS.length raw `div` 8
   in BS.pack
        [ ch
        | p <- [0 .. pxCount - 1]
        , let off = p * 8
              r = max 0.0 (f16ToF32 (readU16Le raw off)) * gain
              g = max 0.0 (f16ToF32 (readU16Le raw (off + 2))) * gain
              b = max 0.0 (f16ToF32 (readU16Le raw (off + 4))) * gain
        , ch <- [acesToSrgb8 r, acesToSrgb8 g, acesToSrgb8 b, 255]
        ]
