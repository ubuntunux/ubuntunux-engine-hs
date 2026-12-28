{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | GPU image creation & upload for `2D`, `2DArray`, `3D`, and `Cube` AOV inspector targets (`Phase 7-A`).
module Ubx.Render.Vk.AovImages
  ( OwnedAovImage (..)
  , createAndUploadAovImage
  , destroyOwnedAovImage
  , buildDemoAovImages
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32, Word8)
import Ubx.Render.Passes.AovInspector (AovTargetInfo (..), AovViewType (..))
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Ubx.Render.Vk.Resources (GpuBuffer (..), createBuffer, destroyBuffer, uploadBufferBytes)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data OwnedAovImage = OwnedAovImage
  { oaiImage :: !Vk.Image
  , oaiMemory :: !Vk.DeviceMemory
  , oaiView :: !Vk.ImageView
  , oaiInfo :: !AovTargetInfo
  }

createAndUploadAovImage ::
  VkContext ->
  Text ->
  AovViewType ->
  Word32 ->
  Word32 ->
  Word32 ->
  ByteString ->
  IO OwnedAovImage
createAndUploadAovImage ctx name viewType rawW rawH rawD rgbaBytes = do
  let dev = ctx.vcDevice
      w = max 1 rawW
      h = max 1 rawH
      (imgType, vkViewType, imgFlags, depth, layers) = case viewType of
        AovTexture2D ->
          (Vk.IMAGE_TYPE_2D, Vk.IMAGE_VIEW_TYPE_2D, zero, 1, 1)
        AovTexture2DArray ->
          (Vk.IMAGE_TYPE_2D, Vk.IMAGE_VIEW_TYPE_2D_ARRAY, zero, 1, max 1 rawD)
        AovTexture3D ->
          (Vk.IMAGE_TYPE_3D, Vk.IMAGE_VIEW_TYPE_3D, zero, max 1 rawD, 1)
        AovTextureCube ->
          (Vk.IMAGE_TYPE_2D, Vk.IMAGE_VIEW_TYPE_CUBE, Vk.IMAGE_CREATE_CUBE_COMPATIBLE_BIT, 1, 6)
      imgInfo :: Vk.ImageCreateInfo '[]
      imgInfo =
        zero
          { Vk.flags = imgFlags
          , Vk.imageType = imgType
          , Vk.format = Vk.FORMAT_R8G8B8A8_UNORM
          , Vk.extent = Vk.Extent3D w h depth
          , Vk.mipLevels = 1
          , Vk.arrayLayers = layers
          , Vk.samples = Vk.SAMPLE_COUNT_1_BIT
          , Vk.tiling = Vk.IMAGE_TILING_OPTIMAL
          , Vk.usage = Vk.IMAGE_USAGE_TRANSFER_DST_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          , Vk.initialLayout = Vk.IMAGE_LAYOUT_UNDEFINED
          }
  img <- Vk.createImage dev imgInfo Nothing
  req <- Vk.getImageMemoryRequirements dev img
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  mem <-
    Vk.allocateMemory dev (zero {Vk.allocationSize = req.size, Vk.memoryTypeIndex = memType}) Nothing
  Vk.bindImageMemory dev img mem 0
  let viewInfo :: Vk.ImageViewCreateInfo '[]
      viewInfo =
        zero
          { Vk.image = img
          , Vk.viewType = vkViewType
          , Vk.format = Vk.FORMAT_R8G8B8A8_UNORM
          , Vk.subresourceRange =
              zero
                { Vk.aspectMask = Vk.IMAGE_ASPECT_COLOR_BIT
                , Vk.baseMipLevel = 0
                , Vk.levelCount = 1
                , Vk.baseArrayLayer = 0
                , Vk.layerCount = layers
                }
          }
  view <- Vk.createImageView dev viewInfo Nothing
  let expectedBytes = fromIntegral w * fromIntegral h * fromIntegral depth * fromIntegral layers * 4
      stagingSize = fromIntegral (max expectedBytes (BS.length rgbaBytes)) :: Vk.DeviceSize
  staging <-
    createBuffer
      ctx
      (max 4 stagingSize)
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  let padded =
        if BS.length rgbaBytes >= expectedBytes
          then rgbaBytes
          else rgbaBytes <> BS.replicate (expectedBytes - BS.length rgbaBytes) 0
  uploadBufferBytes ctx staging padded
  oneShotGfx ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      img
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      layers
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
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 layers)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D w h depth)
    Vk.cmdCopyBufferToImage
      cmd
      staging.gbBuffer
      img
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (V.singleton region)
    cmdImageBarrier2Ex
      cmd
      img
      Vk.IMAGE_ASPECT_COLOR_BIT
      0
      1
      0
      layers
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk13.ACCESS_2_TRANSFER_WRITE_BIT
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  destroyBuffer ctx staging
  let info =
        AovTargetInfo
          { atiName = name
          , atiViewType = viewType
          , atiWidth = w
          , atiHeight = h
          , atiDepthOrLayers = if viewType == AovTextureCube then 6 else max 1 rawD
          , atiMipLevels = 1
          }
  pure (OwnedAovImage img mem view info)

oneShotGfx :: VkContext -> (Vk.CommandBuffer -> IO ()) -> IO ()
oneShotGfx ctx action = do
  let dev = ctx.vcDevice
      alloc :: Vk.CommandBufferAllocateInfo
      alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers dev alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  action cmd
  Vk.endCommandBuffer cmd
  fence <- Vk.createFence dev zero Nothing
  let submit :: Vk.SubmitInfo '[]
      submit = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct submit)) fence
  _ <- Vk.waitForFences dev (V.singleton fence) True maxBound
  Vk.destroyFence dev fence Nothing
  Vk.freeCommandBuffers dev ctx.vcCommandPool cmds

destroyOwnedAovImage :: VkContext -> OwnedAovImage -> IO ()
destroyOwnedAovImage ctx o = do
  let dev = ctx.vcDevice
  Vk.destroyImageView dev o.oaiView Nothing
  Vk.destroyImage dev o.oaiImage Nothing
  Vk.freeMemory dev o.oaiMemory Nothing

toU8 :: Double -> Word8
toU8 x = floor (max 0.0 (min 255.0 x))

buildDemoAovImages :: VkContext -> IO [(Text, OwnedAovImage)]
buildDemoAovImages ctx = do
  let arrColors :: [(Double, Double, Double)]
      arrColors =
        [ (240.0, 90.0, 70.0)
        , (90.0, 225.0, 110.0)
        , (75.0, 150.0, 245.0)
        , (240.0, 210.0, 80.0)
        ]
      arrBytes =
        BS.pack
          [ c
          | (r, g, b) <- arrColors
          , y <- [0 .. 31 :: Int]
          , x <- [0 .. 31 :: Int]
          , let fx = fromIntegral x / 31.0 :: Double
                fy = fromIntegral y / 31.0 :: Double
                ring = min 1.0 (sqrt ((fx - 0.5) ^ (2 :: Int) + (fy - 0.5) ^ (2 :: Int)) * 2.2)
          , c <-
              [ toU8 (r * (0.35 + 0.65 * (1.0 - ring)))
              , toU8 (g * (0.35 + 0.65 * fx))
              , toU8 (b * (0.35 + 0.65 * fy))
              , 255
              ]
          ]
  arr <- createAndUploadAovImage ctx "aov_demo_2d_array" AovTexture2DArray 32 32 4 arrBytes

  let volBytes =
        BS.pack
          [ c
          | z <- [0 .. 7 :: Int]
          , y <- [0 .. 15 :: Int]
          , x <- [0 .. 15 :: Int]
          , let fz = fromIntegral z / 7.0 :: Double
                fy = fromIntegral y / 15.0 :: Double
                fx = fromIntegral x / 15.0 :: Double
          , c <-
              [ toU8 ((0.15 + 0.85 * fz) * 255.0)
              , toU8 ((0.20 + 0.70 * (1.0 - fy)) * 255.0)
              , toU8 ((0.35 + 0.60 * fx * (1.0 - 0.5 * fz)) * 255.0)
              , 255
              ]
          ]
  vol <- createAndUploadAovImage ctx "aov_demo_3d_froxel" AovTexture3D 16 16 8 volBytes

  let cubeColors :: [(Double, Double, Double)]
      cubeColors =
        [ (235.0, 120.0, 80.0)
        , (85.0, 130.0, 220.0)
        , (110.0, 195.0, 255.0)
        , (95.0, 75.0, 55.0)
        , (250.0, 220.0, 120.0)
        , (105.0, 95.0, 185.0)
        ]
      cubeBytes =
        BS.pack
          [ c
          | (r, g, b) <- cubeColors
          , y <- [0 .. 15 :: Int]
          , x <- [0 .. 15 :: Int]
          , let fx = fromIntegral x / 15.0 :: Double
                fy = fromIntegral y / 15.0 :: Double
                border = if x == 0 || y == 0 || x == 15 || y == 15 then 0.45 else 1.0 :: Double
          , c <-
              [ toU8 (r * (0.65 + 0.35 * fx) * border)
              , toU8 (g * (0.65 + 0.35 * (1.0 - fy)) * border)
              , toU8 (b * border)
              , 255
              ]
          ]
  cube <- createAndUploadAovImage ctx "aov_demo_cube_ibl" AovTextureCube 16 16 6 cubeBytes

  pure
    [ ("aov_demo_2d_array", arr)
    , ("aov_demo_3d_froxel", vol)
    , ("aov_demo_cube_ibl", cube)
    ]
