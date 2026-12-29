{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Live `RenderGraph` AOV Inspector Vulkan compute pipeline (`Phase 7-A`).
-- Binds `2D`, `2DArray`, `3D`, and `Cube` samplers safely with 1x1 fallback images (`VVL 0/0`).
module Ubx.Render.Vk.AovPass
  ( AovInspectorPass (..)
  , createAovInspectorPass
  , registerDemoAovTargets
  , resizeAovOutput
  , listAovTargets
  , recordAovInspector
  , recordAovLiveView
  , destroyAovInspectorPass
  )
where

import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Ubx.Render.Passes.AovInspector
  ( AovInspectConfig (..)
  , AovPushConstants (..)
  , AovTargetInfo (..)
  , AovViewType (..)
  , mkAovPushConstants
  )
import Ubx.Render.Vk.AovImages
  ( OwnedAovImage (..)
  , buildDemoAovImages
  , createAndUploadAovImage
  , destroyOwnedAovImage
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.Resources (GpuImage (..), createImage2D, destroyImage)
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data AovInspectorPass = AovInspectorPass
  { aipCtx :: !VkContext
  , aipSetLayout :: !Vk.DescriptorSetLayout
  , aipDescPool :: !Vk.DescriptorPool
  , aipDescSet :: !Vk.DescriptorSet
  , aipPipelineLayout :: !Vk.PipelineLayout
  , aipPipeline :: !Vk.Pipeline
  , aipSampler :: !Vk.Sampler
  , aipOutputStorage :: !(IORef GpuImage)
  , aipFb2d :: !OwnedAovImage
  , aipFb2dArray :: !OwnedAovImage
  , aipFb3d :: !OwnedAovImage
  , aipFbCube :: !OwnedAovImage
  , aipRegistered :: !(IORef (Map Text OwnedAovImage))
  }

createAovInspectorPass :: VkContext -> ByteString -> Word32 -> Word32 -> IO AovInspectorPass
createAovInspectorPass ctx compSpv displayW displayH = do
  let dev = ctx.vcDevice
      mkSamplerBinding b =
        zero
          { Vk.binding = b
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
      storageBinding =
        zero
          { Vk.binding = 4
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.descriptorCount = 1
          , Vk.stageFlags = Vk.SHADER_STAGE_COMPUTE_BIT
          }
      dslInfo :: Vk.DescriptorSetLayoutCreateInfo '[]
      dslInfo =
        zero
          { Vk.bindings =
              V.fromList
                [ mkSamplerBinding 0
                , mkSamplerBinding 1
                , mkSamplerBinding 2
                , mkSamplerBinding 3
                , storageBinding
                ]
          }
  dsl <- Vk.createDescriptorSetLayout dev dslInfo Nothing
  let poolSizes =
        V.fromList
          [ Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER 4
          , Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 1
          ]
      poolInfo :: Vk.DescriptorPoolCreateInfo '[]
      poolInfo = zero {Vk.maxSets = 1, Vk.poolSizes = poolSizes}
  pool <- Vk.createDescriptorPool dev poolInfo Nothing
  sets <-
    Vk.allocateDescriptorSets dev (zero {Vk.descriptorPool = pool, Vk.setLayouts = V.singleton dsl})
  let dset = V.head sets
      pushRange = Vk.PushConstantRange Vk.SHADER_STAGE_COMPUTE_BIT 0 48
      plInfo :: Vk.PipelineLayoutCreateInfo
      plInfo =
        zero
          { Vk.setLayouts = V.singleton dsl
          , Vk.pushConstantRanges = V.singleton pushRange
          }
  pl <- Vk.createPipelineLayout dev plInfo Nothing
  shMod <- Vk.createShaderModule dev (zero {Vk.code = compSpv}) Nothing
  let stageInfo :: Vk.PipelineShaderStageCreateInfo '[]
      stageInfo =
        zero
          { Vk.stage = Vk.SHADER_STAGE_COMPUTE_BIT
          , Vk.module' = shMod
          , Vk.name = "main"
          }
      cpInfo :: Vk.ComputePipelineCreateInfo '[]
      cpInfo = zero {Vk.stage = SomeStruct stageInfo, Vk.layout = pl}
  (_, pipes) <- Vk.createComputePipelines dev zero (V.singleton (SomeStruct cpInfo)) Nothing
  let pipe = V.head pipes
  Vk.destroyShaderModule dev shMod Nothing
  sampler <-
    Vk.createSampler
      dev
      ( zero
          { Vk.magFilter = Vk.FILTER_LINEAR
          , Vk.minFilter = Vk.FILTER_LINEAR
          , Vk.mipmapMode = Vk.SAMPLER_MIPMAP_MODE_NEAREST
          , Vk.addressModeU = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeV = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.addressModeW = Vk.SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE
          , Vk.maxLod = 16.0
          }
      )
      Nothing
  outImg <-
    createImage2D
      ctx
      (max 1 displayW)
      (max 1 displayH)
      Vk.FORMAT_R8G8B8A8_UNORM
      (Vk.IMAGE_USAGE_STORAGE_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT)
      Vk.IMAGE_ASPECT_COLOR_BIT
  outRef <- newIORef outImg
  let px4 = BS.pack [20, 20, 28, 255]
  fb2d <- createAndUploadAovImage ctx "fb_2d" AovTexture2D 1 1 1 px4
  fbArr <- createAndUploadAovImage ctx "fb_2d_array" AovTexture2DArray 1 1 1 px4
  fb3d <- createAndUploadAovImage ctx "fb_3d" AovTexture3D 1 1 1 px4
  fbCube <- createAndUploadAovImage ctx "fb_cube" AovTextureCube 1 1 6 (BS.concat (replicate 6 px4))
  regRef <- newIORef Map.empty
  pure
    AovInspectorPass
      { aipCtx = ctx
      , aipSetLayout = dsl
      , aipDescPool = pool
      , aipDescSet = dset
      , aipPipelineLayout = pl
      , aipPipeline = pipe
      , aipSampler = sampler
      , aipOutputStorage = outRef
      , aipFb2d = fb2d
      , aipFb2dArray = fbArr
      , aipFb3d = fb3d
      , aipFbCube = fbCube
      , aipRegistered = regRef
      }

registerDemoAovTargets :: AovInspectorPass -> IO ()
registerDemoAovTargets pass = do
  items <- buildDemoAovImages pass.aipCtx
  Vk.deviceWaitIdle pass.aipCtx.vcDevice
  oldMap <- readIORef pass.aipRegistered
  let updated = foldl' (\m (k, v) -> Map.insert k v m) oldMap items
  mapM_
    ( \(k, _) -> case Map.lookup k oldMap of
        Just prev -> destroyOwnedAovImage pass.aipCtx prev
        Nothing -> pure ()
    )
    items
  writeIORef pass.aipRegistered updated

resizeAovOutput :: AovInspectorPass -> Word32 -> Word32 -> IO ()
resizeAovOutput pass displayW displayH = do
  let w = max 1 displayW
      h = max 1 displayH
  old <- readIORef pass.aipOutputStorage
  if old.giWidth == w && old.giHeight == h
    then pure ()
    else do
      Vk.deviceWaitIdle pass.aipCtx.vcDevice
      destroyImage pass.aipCtx old
      next <-
        createImage2D
          pass.aipCtx
          w
          h
          Vk.FORMAT_R8G8B8A8_UNORM
          (Vk.IMAGE_USAGE_STORAGE_BIT .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT)
          Vk.IMAGE_ASPECT_COLOR_BIT
      writeIORef pass.aipOutputStorage next

listAovTargets :: AovInspectorPass -> Word32 -> Word32 -> IO [AovTargetInfo]
listAovTargets pass internalW internalH = do
  reg <- readIORef pass.aipRegistered
  let base = AovTargetInfo "internal_color" AovTexture2D internalW internalH 1 1
  pure (base : map oaiInfo (Map.elems reg))

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

-- | Dispatches `aov_inspector.comp` into `outputStorage` and blits onto `displayImage`
-- (which must already be in `TRANSFER_DST_OPTIMAL`).
recordAovInspector ::
  AovInspectorPass ->
  Vk.CommandBuffer ->
  AovInspectConfig ->
  Vk.ImageView ->
  Vk.Image ->
  Word32 ->
  Word32 ->
  IO ()
recordAovInspector pass cmd cfg internalColorView displayImage displayW displayH = do
  reg <- readIORef pass.aipRegistered
  let (viewType, v2d, vArr, v3d, vCube) =
        if cfg.aicTargetName == "internal_color"
          then
            ( AovTexture2D
            , internalColorView
            , pass.aipFb2dArray.oaiView
            , pass.aipFb3d.oaiView
            , pass.aipFbCube.oaiView
            )
          else case Map.lookup cfg.aicTargetName reg of
            Nothing ->
              ( AovTexture2D
              , internalColorView
              , pass.aipFb2dArray.oaiView
              , pass.aipFb3d.oaiView
              , pass.aipFbCube.oaiView
              )
            Just target -> case target.oaiInfo.atiViewType of
              AovTexture2D ->
                ( AovTexture2D
                , target.oaiView
                , pass.aipFb2dArray.oaiView
                , pass.aipFb3d.oaiView
                , pass.aipFbCube.oaiView
                )
              AovTexture2DArray ->
                ( AovTexture2DArray
                , pass.aipFb2d.oaiView
                , target.oaiView
                , pass.aipFb3d.oaiView
                , pass.aipFbCube.oaiView
                )
              AovTexture3D ->
                ( AovTexture3D
                , pass.aipFb2d.oaiView
                , pass.aipFb2dArray.oaiView
                , target.oaiView
                , pass.aipFbCube.oaiView
                )
              AovTextureCube ->
                ( AovTextureCube
                , pass.aipFb2d.oaiView
                , pass.aipFb2dArray.oaiView
                , pass.aipFb3d.oaiView
                , target.oaiView
                )
  recordAovBoundViews pass cmd cfg viewType v2d vArr v3d vCube displayImage displayW displayH

-- | Directly inspect a live `2D` / `2DArray` / `3D` / `Cube` `Vk.ImageView` without allocating.
recordAovLiveView ::
  AovInspectorPass ->
  Vk.CommandBuffer ->
  AovViewType ->
  Vk.ImageView ->
  AovInspectConfig ->
  Vk.Image ->
  Word32 ->
  Word32 ->
  IO ()
recordAovLiveView pass cmd viewType liveView cfg displayImage displayW displayH =
  let (v2d, vArr, v3d, vCube) = case viewType of
        AovTexture2D -> (liveView, pass.aipFb2dArray.oaiView, pass.aipFb3d.oaiView, pass.aipFbCube.oaiView)
        AovTexture2DArray -> (pass.aipFb2d.oaiView, liveView, pass.aipFb3d.oaiView, pass.aipFbCube.oaiView)
        AovTexture3D -> (pass.aipFb2d.oaiView, pass.aipFb2dArray.oaiView, liveView, pass.aipFbCube.oaiView)
        AovTextureCube -> (pass.aipFb2d.oaiView, pass.aipFb2dArray.oaiView, pass.aipFb3d.oaiView, liveView)
   in recordAovBoundViews pass cmd cfg viewType v2d vArr v3d vCube displayImage displayW displayH

recordAovBoundViews ::
  AovInspectorPass ->
  Vk.CommandBuffer ->
  AovInspectConfig ->
  AovViewType ->
  Vk.ImageView ->
  Vk.ImageView ->
  Vk.ImageView ->
  Vk.ImageView ->
  Vk.Image ->
  Word32 ->
  Word32 ->
  IO ()
recordAovBoundViews pass cmd cfg viewType v2d vArr v3d vCube displayImage displayW displayH = do
  outImg <- readIORef pass.aipOutputStorage
  let mkSampled b v =
        zero
          { Vk.dstSet = pass.aipDescSet
          , Vk.dstBinding = b
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
          , Vk.imageInfo =
              V.singleton (Vk.DescriptorImageInfo pass.aipSampler v Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)
          }
      wOut :: Vk.WriteDescriptorSet '[]
      wOut =
        zero
          { Vk.dstSet = pass.aipDescSet
          , Vk.dstBinding = 4
          , Vk.descriptorCount = 1
          , Vk.descriptorType = Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE
          , Vk.imageInfo =
              V.singleton (Vk.DescriptorImageInfo zero outImg.giView Vk.IMAGE_LAYOUT_GENERAL)
          }
      writes =
        V.fromList
          [ SomeStruct (mkSampled 0 v2d)
          , SomeStruct (mkSampled 1 vArr)
          , SomeStruct (mkSampled 2 v3d)
          , SomeStruct (mkSampled 3 vCube)
          , SomeStruct wOut
          ]
  Vk.updateDescriptorSets pass.aipCtx.vcDevice writes V.empty
  cmdImageBarrier2Ex
    cmd
    outImg.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
    zero
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
  let pc = mkAovPushConstants cfg viewType displayW displayH
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_COMPUTE pass.aipPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_COMPUTE
    pass.aipPipelineLayout
    0
    (V.singleton pass.aipDescSet)
    V.empty
  with pc $ \p ->
    Vk.cmdPushConstants cmd pass.aipPipelineLayout Vk.SHADER_STAGE_COMPUTE_BIT 0 48 (castPtr p)
  Vk.cmdDispatch cmd (divCeil pc.apcRectW 8) (divCeil pc.apcRectH 8) 1
  cmdImageBarrier2Ex
    cmd
    outImg.giImage
    Vk.IMAGE_ASPECT_COLOR_BIT
    0
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
    Vk13.ACCESS_2_TRANSFER_READ_BIT
  let sub = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
      o0 = Vk.Offset3D (fromIntegral pc.apcRectX) (fromIntegral pc.apcRectY) 0
      o1 =
        Vk.Offset3D
          (fromIntegral (pc.apcRectX + pc.apcRectW))
          (fromIntegral (pc.apcRectY + pc.apcRectH))
          1
      region = Vk.ImageBlit sub (o0, o1) sub (o0, o1)
  Vk.cmdBlitImage
    cmd
    outImg.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    displayImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    (V.singleton region)
    Vk.FILTER_NEAREST

destroyAovInspectorPass :: AovInspectorPass -> IO ()
destroyAovInspectorPass pass = do
  let dev = pass.aipCtx.vcDevice
  Vk.deviceWaitIdle dev
  reg <- readIORef pass.aipRegistered
  mapM_ (destroyOwnedAovImage pass.aipCtx) (Map.elems reg)
  writeIORef pass.aipRegistered Map.empty
  destroyOwnedAovImage pass.aipCtx pass.aipFb2d
  destroyOwnedAovImage pass.aipCtx pass.aipFb2dArray
  destroyOwnedAovImage pass.aipCtx pass.aipFb3d
  destroyOwnedAovImage pass.aipCtx pass.aipFbCube
  readIORef pass.aipOutputStorage >>= destroyImage pass.aipCtx
  Vk.destroySampler dev pass.aipSampler Nothing
  Vk.destroyPipeline dev pass.aipPipeline Nothing
  Vk.destroyPipelineLayout dev pass.aipPipelineLayout Nothing
  Vk.destroyDescriptorPool dev pass.aipDescPool Nothing
  Vk.destroyDescriptorSetLayout dev pass.aipSetLayout Nothing
