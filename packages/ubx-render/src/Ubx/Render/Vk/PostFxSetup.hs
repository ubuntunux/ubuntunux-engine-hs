{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Dual-Resolution `SceneColor` Mip Chain & `StoneAge Ultra` Compute Post-FX GPU resources.
module Ubx.Render.Vk.PostFxSetup
  ( PostFxResources (..)
  , hdrMip0View
  , createImage2DMips
  , destroyImage2DMips
  , createPostFxResources
  , resetPostFxExposure
  , destroyPostFxResources
  )
where

import Control.Monad (forM_)
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word16, Word32)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (castPtr)
import Ubx.Render.UltraShaders (UltraShaderBundle (..))
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , destroyComputeStage
  , writeCsSampled
  , writeCsSsbo
  , writeCsStorageImg
  )
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Ubx.Render.Vk.CubeImage (f32ToF16)
import Ubx.Render.Vk.FullGfxTypes (GpuImageMipChain (..))
import Ubx.Render.Vk.GBufferTargets (GBufferTargets (..), oneShotGb)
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

createImage2DMips ::
  VkContext ->
  Word32 ->
  Word32 ->
  Word32 ->
  Vk.Format ->
  Vk.ImageUsageFlags ->
  Vk.ImageAspectFlags ->
  IO GpuImageMipChain
createImage2DMips ctx rawW rawH rawMips fmt usage aspect = do
  let dev = ctx.vcDevice
      w = max 1 rawW
      h = max 1 rawH
      maxPossible = max 1 (floor (logBase (2 :: Double) (fromIntegral (max w h))) + 1)
      mips = max 1 (min maxPossible rawMips)
      info :: Vk.ImageCreateInfo '[]
      info =
        zero
          { Vk.imageType = Vk.IMAGE_TYPE_2D
          , Vk.format = fmt
          , Vk.extent = Vk.Extent3D w h 1
          , Vk.mipLevels = mips
          , Vk.arrayLayers = 1
          , Vk.samples = Vk.SAMPLE_COUNT_1_BIT
          , Vk.tiling = Vk.IMAGE_TILING_OPTIMAL
          , Vk.usage = usage
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          , Vk.initialLayout = Vk.IMAGE_LAYOUT_UNDEFINED
          }
  img <- Vk.createImage dev info Nothing
  req <- Vk.getImageMemoryRequirements dev img
  memTy <- findMemoryType ctx (Vk.memoryTypeBits req) Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  mem <-
    Vk.allocateMemory dev (zero {Vk.allocationSize = req.size, Vk.memoryTypeIndex = memTy}) Nothing
  Vk.bindImageMemory dev img mem 0
  let mkView base cnt =
        Vk.createImageView
          dev
          ( zero
              { Vk.image = img
              , Vk.viewType = Vk.IMAGE_VIEW_TYPE_2D
              , Vk.format = fmt
              , Vk.subresourceRange =
                  Vk.ImageSubresourceRange aspect base cnt 0 1
              }
          )
          Nothing
  fullV <- mkView 0 mips
  mipVs <- mapM (`mkView` 1) [0 .. mips - 1]
  pure (GpuImageMipChain img mem fullV mipVs fmt w h mips)

destroyImage2DMips :: VkContext -> GpuImageMipChain -> IO ()
destroyImage2DMips ctx img = do
  let dev = ctx.vcDevice
  mapM_ (\v -> Vk.destroyImageView dev v Nothing) img.gimcMipViews
  Vk.destroyImageView dev img.gimcFullView Nothing
  Vk.destroyImage dev img.gimcImage Nothing
  Vk.freeMemory dev img.gimcMemory Nothing

hdrMip0View :: GpuImageMipChain -> Vk.ImageView
hdrMip0View ch = case ch.gimcMipViews of
  (v0 : _) -> v0
  [] -> ch.gimcFullView

data PostFxResources = PostFxResources
  { pfrPool :: !Vk.DescriptorPool
  , pfrLinearSampler :: !Vk.Sampler
  , pfrNearestSampler :: !Vk.Sampler
  , pfrIntW :: !Word32
  , pfrIntH :: !Word32
  , pfrDispW :: !Word32
  , pfrDispH :: !Word32
  , pfrHdrInternal :: !GpuImageMipChain
  , pfrHdrOpaqueCopy :: !GpuImage
  , pfrHdrTaauA :: !GpuImage
  , pfrHdrTaauB :: !GpuImage
  , pfrHdrRcas :: !GpuImage
  , pfrHdrMotionBlur :: !GpuImage
  , pfrHdrDof :: !GpuImage
  , pfrHdrGodRays :: !GpuImage
  , pfrBloomMips :: ![GpuImage]
  , pfrExposureSsbo :: !GpuBuffer
  , pfrGradeLut3d :: !GpuImage3D
  , pfrLdrTonemapped :: !GpuImage
  , pfrLdrFinal :: !GpuImage
  , pfrDownsampleStages :: ![ComputeStage]
  , pfrAutoExposureStage :: !ComputeStage
  , pfrGodRaysStage :: !ComputeStage
  , pfrBokehDofStage :: !ComputeStage
  , pfrTaauStageA :: !ComputeStage
  , pfrTaauStageB :: !ComputeStage
  , pfrRcasStageA :: !ComputeStage
  , pfrRcasStageB :: !ComputeStage
  , pfrBloomPrefilter :: !ComputeStage
  , pfrBloomDownStages :: ![ComputeStage]
  , pfrBloomUpStages :: ![ComputeStage]
  , pfrMotionBlurStage :: !ComputeStage
  , pfrTonemapStage :: !ComputeStage
  , pfrOutlineStage :: !ComputeStage
  , pfrRetroStage :: !ComputeStage
  , pfrFilmStage :: !ComputeStage
  , pfrPingPong :: !(IORef Bool)
  , pfrHistoryValid :: !(IORef Bool)
  }

makeSampler :: Vk.Device -> Vk.Filter -> IO Vk.Sampler
makeSampler dev flt =
  Vk.createSampler
    dev
    ( zero
        { Vk.magFilter = flt
        , Vk.minFilter = flt
        , Vk.mipmapMode = Vk.SAMPLER_MIPMAP_MODE_LINEAR
        , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
        , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
        , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
        , Vk.maxLod = 12.0
        }
    )
    Nothing

uploadFilmicLut32 :: VkContext -> GpuImage3D -> IO ()
uploadFilmicLut32 ctx lut = do
  let n = 32 :: Int
      nf = 31.0 :: Float
      sampleOne z y x =
        let r = fromIntegral x / nf
            g = fromIntegral y / nf
            b = fromIntegral z / nf
            -- Subtle warm-key / cool-shadow cinematic curve (non-identity, faithful).
            luma = 0.2126 * r + 0.7152 * g + 0.0722 * b
            sc c k = max 0.0 (min 1.0 (c * (0.98 + 0.06 * luma) + k * (1.0 - luma)))
         in [f32ToF16 (sc r 0.008), f32ToF16 (sc g 0.003), f32ToF16 (sc b 0.012), f32ToF16 1.0]
      vals = [w | z <- [0 .. n - 1], y <- [0 .. n - 1], x <- [0 .. n - 1], w <- sampleOne z y x] :: [Word16]
      vec = VS.fromList vals
      byteLen = VS.length vec * 2
  stage <-
    createBuffer
      ctx
      (fromIntegral byteLen)
      Vk.BUFFER_USAGE_TRANSFER_SRC_BIT
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  withArray vals $ \ptr -> do
    bs <- BS.packCStringLen (castPtr ptr, byteLen)
    uploadBufferBytes ctx stage bs
  oneShotGb ctx $ \cmd -> do
    cmdImageBarrier2Ex
      cmd
      lut.gi3Image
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
      stage.gbBuffer
      lut.gi3Image
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      ( V.singleton
          ( Vk.BufferImageCopy
              0
              0
              0
              (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
              (Vk.Offset3D 0 0 0)
              (Vk.Extent3D 32 32 32)
          )
      )
    cmdImageBarrier2Ex
      cmd
      lut.gi3Image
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
  destroyBuffer ctx stage

createPostFxResources ::
  VkContext ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  GBufferTargets ->
  UltraShaderBundle ->
  IO PostFxResources
createPostFxResources ctx intW intH dispW dispH gbuf sh = do
  let dev = ctx.vcDevice
      f16 = Vk.FORMAT_R16G16B16A16_SFLOAT
      u8 = Vk.FORMAT_R8G8B8A8_UNORM
      asp = Vk.IMAGE_ASPECT_COLOR_BIT
      uHdr =
        Vk.IMAGE_USAGE_STORAGE_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      uLdr = uHdr
  linSmp <- makeSampler dev Vk.FILTER_LINEAR
  nearSmp <- makeSampler dev Vk.FILTER_NEAREST
  hdrInt <- createImage2DMips ctx intW intH 5 f16 uHdr asp
  hdrOp <- createImage2D ctx intW intH f16 uHdr asp
  taauA <- createImage2D ctx dispW dispH f16 uHdr asp
  taauB <- createImage2D ctx dispW dispH f16 uHdr asp
  rcas <- createImage2D ctx dispW dispH f16 uHdr asp
  mblur <- createImage2D ctx dispW dispH f16 uHdr asp
  dof <- createImage2D ctx intW intH f16 uHdr asp
  godr <- createImage2D ctx dispW dispH f16 uHdr asp
  let bloomSize lvl = (max 1 (dispW `div` (2 ^ lvl)), max 1 (dispH `div` (2 ^ lvl)))
  bloomMips <-
    mapM (\l -> let (bw, bh) = bloomSize l in createImage2D ctx bw bh f16 uHdr asp) [1 .. 5 :: Int]
  expBuf <-
    createBuffer
      ctx
      16
      (Vk.BUFFER_USAGE_STORAGE_BUFFER_BIT .|. Vk.BUFFER_USAGE_TRANSFER_DST_BIT)
      (Vk.MEMORY_PROPERTY_HOST_VISIBLE_BIT .|. Vk.MEMORY_PROPERTY_HOST_COHERENT_BIT)
  withArray [1.0 :: Float, 1.0, 1.0, 0.0] $ \ptr ->
    BS.packCStringLen (castPtr ptr, 16) >>= uploadBufferBytes ctx expBuf
  lut3d <-
    createImage3D
      ctx
      32
      32
      32
      f16
      (Vk.IMAGE_USAGE_SAMPLED_BIT .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT)
  uploadFilmicLut32 ctx lut3d
  ldrTone <- createImage2D ctx dispW dispH u8 uLdr asp
  ldrFin <- createImage2D ctx dispW dispH u8 uLdr asp

  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 32
          , Vk.poolSizes =
              V.fromList
                [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 64
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 40
                , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER 8
                ]
          }
      )
      Nothing
  let smp = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
      img = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
      buf = Vk.DESCRIPTOR_TYPE_STORAGE_BUFFER
      mkS1 = [(0, smp), (1, img)]
      wirePair st srcV dstV = do
        writeCsSampled dev st.csDescSet 0 linSmp srcV
        writeCsStorageImg dev st.csDescSet 1 dstV
  downStages <-
    mapM
      ( \(sv, dv) -> do
          st <- createComputeStage dev pool mkS1 16 sh.usbDownsampleMips "main"
          wirePair st sv dv
          pure st
      )
      (zip hdrInt.gimcMipViews (drop 1 hdrInt.gimcMipViews))
  autoExp <- createComputeStage dev pool [(0, smp), (1, buf)] 32 sh.usbAutoExposure "main"
  writeCsSampled dev autoExp.csDescSet 0 linSmp hdrInt.gimcFullView
  writeCsSsbo dev autoExp.csDescSet 1 expBuf.gbBuffer

  godSt <- createComputeStage dev pool mkS1 32 sh.usbGodRays "main"
  writeCsSampled dev godSt.csDescSet 0 nearSmp gbuf.gbtDepth.giView
  writeCsStorageImg dev godSt.csDescSet 1 godr.giView

  dofSt <- createComputeStage dev pool [(0, smp), (1, smp), (2, img)] 32 sh.usbBokehDof "main"
  writeCsSampled dev dofSt.csDescSet 0 linSmp hdrInt.gimcFullView
  writeCsSampled dev dofSt.csDescSet 1 nearSmp gbuf.gbtDepth.giView
  writeCsStorageImg dev dofSt.csDescSet 2 dof.giView

  let mkTaau histV outV = do
        st <-
          createComputeStage
            dev
            pool
            [(0, smp), (1, smp), (2, smp), (3, smp), (4, img)]
            32
            sh.usbTaauResolve
            "main"
        writeCsSampled dev st.csDescSet 0 linSmp dof.giView
        writeCsSampled dev st.csDescSet 1 linSmp histV
        writeCsSampled dev st.csDescSet 2 nearSmp gbuf.gbtRt3Velocity.giView
        writeCsSampled dev st.csDescSet 3 nearSmp gbuf.gbtDepth.giView
        writeCsStorageImg dev st.csDescSet 4 outV
        pure st
  taauStA <- mkTaau taauB.giView taauA.giView
  taauStB <- mkTaau taauA.giView taauB.giView

  let mkRcas inV = do
        st <- createComputeStage dev pool mkS1 16 sh.usbRcasHdr "main"
        wirePair st inV rcas.giView
        pure st
  rcasStA <- mkRcas taauA.giView
  rcasStB <- mkRcas taauB.giView

  bloomM0 <- case bloomMips of
    (m0 : _) -> pure m0
    [] -> fail "impossible: empty bloomMips"
  blmPre <- createComputeStage dev pool mkS1 32 sh.usbBloomDualFilter "main"
  wirePair blmPre rcas.giView bloomM0.giView
  blmDown <-
    mapM
      ( \(s, d) -> do
          st <- createComputeStage dev pool mkS1 32 sh.usbBloomDualFilter "main"
          wirePair st s.giView d.giView
          pure st
      )
      (zip bloomMips (drop 1 bloomMips))
  blmUp <-
    mapM
      ( \(s, d) -> do
          st <- createComputeStage dev pool mkS1 32 sh.usbBloomDualFilter "main"
          wirePair st s.giView d.giView
          pure st
      )
      (zip (reverse (drop 1 bloomMips)) (reverse (take 4 bloomMips)))

  mbSt <- createComputeStage dev pool [(0, smp), (1, smp), (2, img)] 32 sh.usbMotionBlur "main"
  writeCsSampled dev mbSt.csDescSet 0 linSmp rcas.giView
  writeCsSampled dev mbSt.csDescSet 1 nearSmp gbuf.gbtRt3Velocity.giView
  writeCsStorageImg dev mbSt.csDescSet 2 mblur.giView

  toneSt <-
    createComputeStage
      dev
      pool
      [(0, smp), (1, smp), (2, smp), (3, smp), (4, buf), (5, img)]
      48
      sh.usbTonemapGrade
      "main"
  writeCsSampled dev toneSt.csDescSet 0 linSmp mblur.giView
  writeCsSampled dev toneSt.csDescSet 1 linSmp bloomM0.giView
  writeCsSampled dev toneSt.csDescSet 2 linSmp godr.giView
  writeCsSampled dev toneSt.csDescSet 3 linSmp lut3d.gi3View
  writeCsSsbo dev toneSt.csDescSet 4 expBuf.gbBuffer
  writeCsStorageImg dev toneSt.csDescSet 5 ldrTone.giView

  outSt <-
    createComputeStage dev pool [(0, smp), (1, smp), (2, smp), (3, img)] 32 sh.usbStylizedOutline "main"
  writeCsSampled dev outSt.csDescSet 0 nearSmp ldrTone.giView
  writeCsSampled dev outSt.csDescSet 1 nearSmp gbuf.gbtDepth.giView
  writeCsSampled dev outSt.csDescSet 2 nearSmp gbuf.gbtRt2Normal.giView
  writeCsStorageImg dev outSt.csDescSet 3 ldrFin.giView

  retSt <- createComputeStage dev pool mkS1 32 sh.usbRetro16Bit "main"
  wirePair retSt ldrTone.giView ldrFin.giView

  filmSt <- createComputeStage dev pool [(0, img), (1, img)] 48 sh.usbLookdevPostFx "main"
  writeCsStorageImg dev filmSt.csDescSet 0 ldrTone.giView
  writeCsStorageImg dev filmSt.csDescSet 1 ldrFin.giView

  ppRef <- newIORef False
  hvRef <- newIORef False
  oneShotGb ctx $ \cmd -> do
    let initRd vkImg mips =
          forM_ [0 .. mips - 1] $ \lvl ->
            cmdImageBarrier2Ex
              cmd
              vkImg
              Vk.IMAGE_ASPECT_COLOR_BIT
              lvl
              1
              0
              1
              Vk.QUEUE_FAMILY_IGNORED
              Vk.QUEUE_FAMILY_IGNORED
              Vk.IMAGE_LAYOUT_UNDEFINED
              Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
              Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
              zero
              Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
              Vk13.ACCESS_2_SHADER_READ_BIT
    initRd taauA.giImage 1
    initRd taauB.giImage 1
    initRd hdrOp.giImage 1
    initRd hdrInt.gimcImage hdrInt.gimcMipLevels
  pure $
    PostFxResources
      pool
      linSmp
      nearSmp
      intW
      intH
      dispW
      dispH
      hdrInt
      hdrOp
      taauA
      taauB
      rcas
      mblur
      dof
      godr
      bloomMips
      expBuf
      lut3d
      ldrTone
      ldrFin
      downStages
      autoExp
      godSt
      dofSt
      taauStA
      taauStB
      rcasStA
      rcasStB
      blmPre
      blmDown
      blmUp
      mbSt
      toneSt
      outSt
      retSt
      filmSt
      ppRef
      hvRef

resetPostFxExposure :: VkContext -> PostFxResources -> IO ()
resetPostFxExposure ctx r =
  withArray [1.0 :: Float, 1.0, 1.0, 0.0] $ \ptr ->
    BS.packCStringLen (castPtr ptr, 16) >>= uploadBufferBytes ctx r.pfrExposureSsbo

destroyPostFxResources :: VkContext -> PostFxResources -> IO ()
destroyPostFxResources ctx r = do
  let dev = ctx.vcDevice
      allSt =
        r.pfrDownsampleStages
          <> [r.pfrAutoExposureStage, r.pfrGodRaysStage, r.pfrBokehDofStage]
          <> [r.pfrTaauStageA, r.pfrTaauStageB, r.pfrRcasStageA, r.pfrRcasStageB]
          <> [r.pfrBloomPrefilter]
          <> r.pfrBloomDownStages
          <> r.pfrBloomUpStages
          <> [r.pfrMotionBlurStage, r.pfrTonemapStage, r.pfrOutlineStage, r.pfrRetroStage, r.pfrFilmStage]
  mapM_ (destroyComputeStage dev) allSt
  Vk.destroyDescriptorPool dev r.pfrPool Nothing
  Vk.destroySampler dev r.pfrNearestSampler Nothing
  Vk.destroySampler dev r.pfrLinearSampler Nothing
  mapM_
    (destroyImage ctx)
    ( [ r.pfrLdrFinal
      , r.pfrLdrTonemapped
      , r.pfrHdrGodRays
      , r.pfrHdrDof
      , r.pfrHdrMotionBlur
      , r.pfrHdrRcas
      , r.pfrHdrTaauB
      , r.pfrHdrTaauA
      , r.pfrHdrOpaqueCopy
      ]
        <> r.pfrBloomMips
    )
  destroyImage3D ctx r.pfrGradeLut3d
  destroyBuffer ctx r.pfrExposureSsbo
  destroyImage2DMips ctx r.pfrHdrInternal
