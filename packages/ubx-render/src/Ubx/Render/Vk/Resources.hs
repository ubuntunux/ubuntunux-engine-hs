{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , uploadBufferBytes
  , destroyBuffer
  , createImage2D
  , createImage3D
  , createImageView2D
  , destroyImage
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Word (Word32)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

data GpuBuffer = GpuBuffer
  { gbBuffer :: !Vk.Buffer
  , gbMemory :: !Vk.DeviceMemory
  , gbSize :: !Vk.DeviceSize
  }

data GpuImage = GpuImage
  { giImage :: !Vk.Image
  , giMemory :: !Vk.DeviceMemory
  , giView :: !Vk.ImageView
  , giFormat :: !Vk.Format
  , giWidth :: !Word32
  , giHeight :: !Word32
  }

createBuffer ::
  VkContext -> Vk.DeviceSize -> Vk.BufferUsageFlags -> Vk.MemoryPropertyFlags -> IO GpuBuffer
createBuffer ctx sz usage memProps = do
  let info :: Vk.BufferCreateInfo '[]
      info =
        zero
          { Vk.size = sz
          , Vk.usage = usage
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          }
  buf <- Vk.createBuffer ctx.vcDevice info Nothing
  req <- Vk.getBufferMemoryRequirements ctx.vcDevice buf
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) memProps
  let allocInfo :: Vk.MemoryAllocateInfo '[]
      allocInfo =
        zero
          { Vk.allocationSize = req.size
          , Vk.memoryTypeIndex = memType
          }
  mem <- Vk.allocateMemory ctx.vcDevice allocInfo Nothing
  Vk.bindBufferMemory ctx.vcDevice buf mem 0
  pure (GpuBuffer buf mem sz)

uploadBufferBytes :: VkContext -> GpuBuffer -> ByteString -> IO ()
uploadBufferBytes ctx buf bs = do
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 buf.gbSize zero
  unsafeUseAsCStringLen bs $ \(src, len) ->
    copyBytes (castPtr ptr) src (min len (fromIntegral buf.gbSize))
  Vk.unmapMemory ctx.vcDevice buf.gbMemory

destroyBuffer :: VkContext -> GpuBuffer -> IO ()
destroyBuffer ctx buf = do
  Vk.destroyBuffer ctx.vcDevice buf.gbBuffer Nothing
  Vk.freeMemory ctx.vcDevice buf.gbMemory Nothing

createImageView2D :: VkContext -> Vk.Image -> Vk.Format -> Vk.ImageAspectFlags -> IO Vk.ImageView
createImageView2D ctx img fmt aspect = do
  let info :: Vk.ImageViewCreateInfo '[]
      info =
        zero
          { Vk.image = img
          , Vk.viewType = Vk.IMAGE_VIEW_TYPE_2D
          , Vk.format = fmt
          , Vk.subresourceRange =
              zero
                { Vk.aspectMask = aspect
                , Vk.baseMipLevel = 0
                , Vk.levelCount = 1
                , Vk.baseArrayLayer = 0
                , Vk.layerCount = 1
                }
          }
  Vk.createImageView ctx.vcDevice info Nothing

createImage2D ::
  VkContext ->
  Word32 ->
  Word32 ->
  Vk.Format ->
  Vk.ImageUsageFlags ->
  Vk.ImageAspectFlags ->
  IO GpuImage
createImage2D ctx w h fmt usage aspect = do
  let info :: Vk.ImageCreateInfo '[]
      info =
        zero
          { Vk.imageType = Vk.IMAGE_TYPE_2D
          , Vk.format = fmt
          , Vk.extent = Vk.Extent3D w h 1
          , Vk.mipLevels = 1
          , Vk.arrayLayers = 1
          , Vk.samples = Vk.SAMPLE_COUNT_1_BIT
          , Vk.tiling = Vk.IMAGE_TILING_OPTIMAL
          , Vk.usage = usage
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          , Vk.initialLayout = Vk.IMAGE_LAYOUT_UNDEFINED
          }
  img <- Vk.createImage ctx.vcDevice info Nothing
  req <- Vk.getImageMemoryRequirements ctx.vcDevice img
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) (Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT .|. zero)
  let allocInfo :: Vk.MemoryAllocateInfo '[]
      allocInfo =
        zero
          { Vk.allocationSize = req.size
          , Vk.memoryTypeIndex = memType
          }
  mem <- Vk.allocateMemory ctx.vcDevice allocInfo Nothing
  Vk.bindImageMemory ctx.vcDevice img mem 0
  view <- createImageView2D ctx img fmt aspect
  pure (GpuImage img mem view fmt w h)

createImage3D ::
  VkContext ->
  Word32 ->
  Word32 ->
  Word32 ->
  Vk.Format ->
  Vk.ImageUsageFlags ->
  IO GpuImage
createImage3D ctx w h d fmt usage = do
  let info :: Vk.ImageCreateInfo '[]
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
  img <- Vk.createImage ctx.vcDevice info Nothing
  req <- Vk.getImageMemoryRequirements ctx.vcDevice img
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  let allocInfo :: Vk.MemoryAllocateInfo '[]
      allocInfo = zero {Vk.allocationSize = req.size, Vk.memoryTypeIndex = memType}
  mem <- Vk.allocateMemory ctx.vcDevice allocInfo Nothing
  Vk.bindImageMemory ctx.vcDevice img mem 0
  let vInfo :: Vk.ImageViewCreateInfo '[]
      vInfo =
        zero
          { Vk.image = img
          , Vk.viewType = Vk.IMAGE_VIEW_TYPE_3D
          , Vk.format = fmt
          , Vk.subresourceRange =
              zero
                { Vk.aspectMask = Vk.IMAGE_ASPECT_COLOR_BIT
                , Vk.baseMipLevel = 0
                , Vk.levelCount = 1
                , Vk.baseArrayLayer = 0
                , Vk.layerCount = 1
                }
          }
  view <- Vk.createImageView ctx.vcDevice vInfo Nothing
  pure (GpuImage img mem view fmt w h)

destroyImage :: VkContext -> GpuImage -> IO ()
destroyImage ctx img = do
  Vk.destroyImageView ctx.vcDevice img.giView Nothing
  Vk.destroyImage ctx.vcDevice img.giImage Nothing
  Vk.freeMemory ctx.vcDevice img.giMemory Nothing
