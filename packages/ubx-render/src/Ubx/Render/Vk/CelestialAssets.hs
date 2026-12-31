{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | GPU loader & 64B push constant layout for StoneAge Bruneton atmosphere LUTs,
-- 3D volumetric cloud noise, textured Moon (BC3), and 4K Milky Way (BC7).
module Ubx.Render.Vk.CelestialAssets
  ( CelestialEnvPc (..)
  , CelestialGpuAssets (..)
  , defaultCelestialEnvPc
  , uploadImage2DBytes
  , loadCelestialGpuAssets
  , destroyCelestialGpuAssets
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Storable (Storable (..))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Ubx.Core.Math (Vec3 (..), Vec4 (..))
import Ubx.Render.StoneAgeConstants
  ( forestFogStartDist
  , forestFogTint
  , forestGroundBounceAlbedo
  , oceanWindBase
  )
import Ubx.Render.TextureBinary
  ( DdsTexFormat (..)
  , DecodedDds (..)
  , decodeDdsBytes
  , packCloudAndNoise3dRgba8
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.GBufferTargets (oneShotGb)
import Ubx.Render.Vk.Resources
  ( GpuBuffer (..)
  , GpuImage (..)
  , createBuffer
  , createImage2D
  , destroyBuffer
  , destroyImage
  , uploadBufferBytes
  )
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..), createImage3D, destroyImage3D)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

-- | 64-byte push constant matching `atmo_ultra_composite.comp` (`CelestialEnvPc`).
data CelestialEnvPc = CelestialEnvPc
  { cepMoonPhase :: !Float
  , cepEclipseProgress :: !Float
  , cepEclipseTotality :: !Float
  , cepCloudCoverageOverride :: !Float
  , cepFogTintStart :: !Vec4
  , cepWeatherWind :: !Vec4
  , cepGroundBounceFlags :: !Vec4
  }
  deriving stock (Eq, Show)

instance Storable CelestialEnvPc where
  sizeOf _ = 64
  alignment _ = 4
  peek p =
    CelestialEnvPc
      <$> peekByteOff p 0
      <*> peekByteOff p 4
      <*> peekByteOff p 8
      <*> peekByteOff p 12
      <*> peekByteOff p 16
      <*> peekByteOff p 32
      <*> peekByteOff p 48
  poke p u = do
    pokeByteOff p 0 u.cepMoonPhase
    pokeByteOff p 4 u.cepEclipseProgress
    pokeByteOff p 8 u.cepEclipseTotality
    pokeByteOff p 12 u.cepCloudCoverageOverride
    pokeByteOff p 16 u.cepFogTintStart
    pokeByteOff p 32 u.cepWeatherWind
    pokeByteOff p 48 u.cepGroundBounceFlags

defaultCelestialEnvPc :: Float -> Float -> Float -> Float -> Float -> CelestialEnvPc
defaultCelestialEnvPc moonPhase eclipseProg totality cloudCov rainInt =
  CelestialEnvPc
    { cepMoonPhase = moonPhase
    , cepEclipseProgress = eclipseProg
    , cepEclipseTotality = totality
    , cepCloudCoverageOverride = cloudCov
    , cepFogTintStart =
        Vec4 forestFogTint.v3x forestFogTint.v3y forestFogTint.v3z forestFogStartDist
    , cepWeatherWind = Vec4 rainInt rainInt 0.85 0.52
    , cepGroundBounceFlags =
        Vec4
          forestGroundBounceAlbedo.v3x
          forestGroundBounceAlbedo.v3y
          forestGroundBounceAlbedo.v3z
          (oceanWindBase * 0.2)
    }

data CelestialGpuAssets = CelestialGpuAssets
  { cgaTransmittance :: !(Maybe GpuImage)
  , cgaIrradiance :: !(Maybe GpuImage)
  , cgaScattering :: !(Maybe GpuImage3D)
  , cgaCloud3d :: !GpuImage3D
  , cgaMoon :: !GpuImage
  , cgaMilkyWay :: !GpuImage
  , cgaHasPrecompAtmo :: !Bool
  }

ddsToVkFormat :: DdsTexFormat -> Vk.Format
ddsToVkFormat DdsR8Unorm = Vk.FORMAT_R8_UNORM
ddsToVkFormat DdsR32Float = Vk.FORMAT_R32_SFLOAT
ddsToVkFormat DdsRgba8Unorm = Vk.FORMAT_R8G8B8A8_UNORM
ddsToVkFormat DdsRgba8Srgb = Vk.FORMAT_R8G8B8A8_SRGB
ddsToVkFormat DdsRgba16Float = Vk.FORMAT_R16G16B16A16_SFLOAT
ddsToVkFormat DdsRgba32Float = Vk.FORMAT_R32G32B32A32_SFLOAT
ddsToVkFormat DdsBc1Unorm = Vk.FORMAT_BC1_RGBA_UNORM_BLOCK
ddsToVkFormat DdsBc3Unorm = Vk.FORMAT_BC3_UNORM_BLOCK
ddsToVkFormat DdsBc7Unorm = Vk.FORMAT_BC7_UNORM_BLOCK

uploadImage2DBytes :: VkContext -> Word32 -> Word32 -> Vk.Format -> ByteString -> IO GpuImage
uploadImage2DBytes ctx w h fmt bytes = do
  let usage = Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      sz = fromIntegral (max 1 (BS.length bytes)) :: Vk.DeviceSize
  img <- createImage2D ctx (max 1 w) (max 1 h) fmt usage Vk.IMAGE_ASPECT_COLOR_BIT
  stg <-
    createBuffer
      ctx
      sz
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  uploadBufferBytes ctx stg bytes
  oneShotGb ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      img.giImage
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
            { Vk.bufferOffset = 0
            , Vk.bufferRowLength = 0
            , Vk.bufferImageHeight = 0
            , Vk.imageSubresource = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
            , Vk.imageOffset = Vk.Offset3D 0 0 0
            , Vk.imageExtent = Vk.Extent3D (max 1 w) (max 1 h) 1
            }
    Vk.cmdCopyBufferToImage
      cmd
      stg.gbBuffer
      img.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (V.singleton region)
    cmdImageBarrier2Ex
      cmd
      img.giImage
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
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  destroyBuffer ctx stg
  pure img

uploadImage3DBytes ::
  VkContext -> Word32 -> Word32 -> Word32 -> Vk.Format -> ByteString -> IO GpuImage3D
uploadImage3DBytes ctx w h d fmt bytes = do
  let usage = Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      sz = fromIntegral (max 1 (BS.length bytes)) :: Vk.DeviceSize
  img <- createImage3D ctx (max 1 w) (max 1 h) (max 1 d) fmt usage
  stg <-
    createBuffer
      ctx
      sz
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  uploadBufferBytes ctx stg bytes
  oneShotGb ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      img.gi3Image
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
            { Vk.bufferOffset = 0
            , Vk.bufferRowLength = 0
            , Vk.bufferImageHeight = 0
            , Vk.imageSubresource = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
            , Vk.imageOffset = Vk.Offset3D 0 0 0
            , Vk.imageExtent = Vk.Extent3D (max 1 w) (max 1 h) (max 1 d)
            }
    Vk.cmdCopyBufferToImage
      cmd
      stg.gbBuffer
      img.gi3Image
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (V.singleton region)
    cmdImageBarrier2Ex
      cmd
      img.gi3Image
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
      Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      Vk13.ACCESS_2_SHADER_READ_BIT
  destroyBuffer ctx stg
  pure img

resolveAssetFile :: FilePath -> FilePath -> IO (Maybe FilePath)
resolveAssetFile projectRoot rel = go cands
 where
  cands =
    [ projectRoot </> "assets" </> rel
    , projectRoot </> "ubuntunux-engine-hs" </> "assets" </> rel
    ]
  go [] = pure Nothing
  go (p : ps) = do
    ok <- doesFileExist p
    if ok then pure (Just p) else go ps

tryLoadDds :: FilePath -> FilePath -> IO (Maybe DecodedDds)
tryLoadDds projectRoot rel = do
  mp <- resolveAssetFile projectRoot rel
  case mp of
    Nothing -> pure Nothing
    Just p -> do
      bs <- BS.readFile p
      pure (either (const Nothing) Just (decodeDdsBytes bs))

fallback2D :: VkContext -> IO GpuImage
fallback2D ctx =
  uploadImage2DBytes ctx 1 1 Vk.FORMAT_R8G8B8A8_UNORM (BS.pack [0, 0, 0, 0])

fallback3D :: VkContext -> IO GpuImage3D
fallback3D ctx =
  uploadImage3DBytes ctx 2 2 2 Vk.FORMAT_R8G8B8A8_UNORM (BS.replicate (2 * 2 * 2 * 4) 128)

loadCelestialGpuAssets :: VkContext -> FilePath -> IO CelestialGpuAssets
loadCelestialGpuAssets ctx projectRoot = do
  mTrans <- tryLoadDds projectRoot "textures/precomputed_atmosphere/transmittance.dds"
  mIrr <- tryLoadDds projectRoot "textures/precomputed_atmosphere/irradiance.dds"
  mScat <- tryLoadDds projectRoot "textures/precomputed_atmosphere/scattering.dds"
  mCloud <- tryLoadDds projectRoot "textures/precomputed_atmosphere/cloud_3d.dds"
  mNoise <- tryLoadDds projectRoot "textures/precomputed_atmosphere/noise_3d.dds"
  mMoon <- tryLoadDds projectRoot "textures/sky/moon.dds"
  mMilky <- tryLoadDds projectRoot "textures/sky/milky_way.dds"

  gTrans <-
    mapM
      (\d -> uploadImage2DBytes ctx d.ddWidth d.ddHeight (ddsToVkFormat d.ddFormat) d.ddMip0Bytes)
      mTrans
  gIrr <-
    mapM
      (\d -> uploadImage2DBytes ctx d.ddWidth d.ddHeight (ddsToVkFormat d.ddFormat) d.ddMip0Bytes)
      mIrr
  gScat <-
    case mScat of
      Just d
        | d.ddIs3D ->
            Just
              <$> uploadImage3DBytes ctx d.ddWidth d.ddHeight d.ddDepth (ddsToVkFormat d.ddFormat) d.ddMip0Bytes
      _ -> pure Nothing

  gCloud <-
    case mCloud of
      Just c ->
        case packCloudAndNoise3dRgba8 c mNoise of
          Right packed ->
            uploadImage3DBytes ctx c.ddWidth c.ddHeight c.ddDepth Vk.FORMAT_R8G8B8A8_UNORM packed
          Left _ -> fallback3D ctx
      Nothing -> fallback3D ctx

  gMoon <-
    case mMoon of
      Just d -> uploadImage2DBytes ctx d.ddWidth d.ddHeight (ddsToVkFormat d.ddFormat) d.ddMip0Bytes
      Nothing -> fallback2D ctx
  gMilky <-
    case mMilky of
      Just d -> uploadImage2DBytes ctx d.ddWidth d.ddHeight (ddsToVkFormat d.ddFormat) d.ddMip0Bytes
      Nothing -> fallback2D ctx

  let hasPrecomp = isJust gTrans && isJust gIrr && isJust gScat
  pure
    CelestialGpuAssets
      { cgaTransmittance = gTrans
      , cgaIrradiance = gIrr
      , cgaScattering = gScat
      , cgaCloud3d = gCloud
      , cgaMoon = gMoon
      , cgaMilkyWay = gMilky
      , cgaHasPrecompAtmo = hasPrecomp
      }

destroyCelestialGpuAssets :: VkContext -> CelestialGpuAssets -> IO ()
destroyCelestialGpuAssets ctx a = do
  mapM_ (destroyImage ctx) a.cgaTransmittance
  mapM_ (destroyImage ctx) a.cgaIrradiance
  mapM_ (destroyImage3D ctx) a.cgaScattering
  destroyImage3D ctx a.cgaCloud3d
  destroyImage ctx a.cgaMoon
  destroyImage ctx a.cgaMilkyWay
