{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Lifetime, frame upload, GPU telemetry readback, and submission wrapper for `StoneAge Ultra`.
module Ubx.Render.Vk.FullGfxRuntime
  ( FullGraphicsRuntime (..)
  , FullGraphicsFrameExtras (..)
  , emptyFullGraphicsFrameExtras
  , applyFullGfxFrameExtras
  , createFullGraphicsRuntime
  , createFullGraphicsRuntimeWithTerrain
  , createFullGraphicsRuntimeWithCtx
  , createFullGraphicsRuntimeWithCtxTerrain
  , uploadFullGfxFrameInputs
  , readFullGfxFrameResult
  , renderFullGfxFrame
  , readbackFullGfxRgba
  , readbackFullGfxPng
  , readFullGfxValidationCounters
  , resetFullGfxTemporalHistory
  , uploadFullGfxParticles
  , uploadFullGfxRibbonVerts
  , destroyFullGraphicsRuntime
  )
where

import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable)
import Ubx.Core.Math (Mat4, Vec3, Vec4)
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.MeshAssets (LoadedMeshData)
import Ubx.Render.Passes.DeferredLight (DeferredDecalGpu, LightDataGpu)
import Ubx.Render.Passes.ShadowCsm (buildTexelSnappedCsmCascades)
import Ubx.Render.Passes.UiOverlay (HudTextLabel)
import Ubx.Render.Types (RendererConfig (..), ValidationCounters)
import Ubx.Render.UltraOptions (UltraRenderOptions (..))
import Ubx.Render.UltraShaders (UltraShaderBundle)
import Ubx.Render.UltraShowcase (ShowcaseFrameInputs (..))
import Ubx.Render.Vk.Bindless (uploadBindlessFrameData)
import Ubx.Render.Vk.Context (VkContext (..), createVkContext, readValidationCounters)
import Ubx.Render.Vk.DeferredSetup (GiCameraUbo (..))
import Ubx.Render.Vk.FullGfxRecord (recordFullGfxUltraFrame)
import Ubx.Render.Vk.FullGfxSetup
  ( FullGfxHandles (..)
  , createFullGfxHandlesWithTerrain
  , destroyFullGfxHandles
  )
import Ubx.Render.Vk.FullGfxTypes
  ( FullGfxFrameResult (..)
  , FullGfxOutput (..)
  , FullGfxPassTimings (..)
  , FxVertex
  , GpuParticle
  , emptyPassTimings
  )
import Ubx.Render.Vk.FullGfxUniforms
  ( buildClusterCameraUbo
  , buildCullCameraUbo
  , buildFogLights
  , buildFrameUniform
  , buildFroxelUltraUbo
  , buildInstanceDataList
  , buildMaterialDataList
  , buildSkyCompositeUniform
  , buildUltraLightingUbo
  , partitionShowcaseDraws
  )
import Ubx.Render.Vk.GBufferTargets (readbackImageRaw)
import Ubx.Render.Vk.ParticlesOverlayPass
  ( resetParticlesBuffer
  , uploadCustomParticles
  , uploadRibbonVertices
  )
import Ubx.Render.Vk.PostFxSetup (PostFxResources (..), resetPostFxExposure, uploadColorGradeLut32)
import Ubx.Render.Vk.Resources (GpuBuffer (..))
import Ubx.Render.Vk.UiComponentPipe (StyledUiQuadGpu)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

data FullGraphicsRuntime = FullGraphicsRuntime
  { fgrHandles :: !FullGfxHandles
  , fgrLutsBaked :: !(IORef Bool)
  , fgrInFlightFence :: !Vk.Fence
  }

data FullGraphicsFrameExtras = FullGraphicsFrameExtras
  { fgfeCurrBones :: !(Maybe [Mat4])
  , fgfePrevBones :: !(Maybe [Mat4])
  , fgfeParticles :: !(Maybe [GpuParticle])
  , fgfeRibbonVerts :: !(Maybe [FxVertex])
  , fgfeExtraDecals :: ![DeferredDecalGpu]
  , fgfeExtraLights :: ![LightDataGpu]
  , fgfeExtraHudLines :: ![Text]
  , fgfeExtraWireSegments :: ![(Vec3, Vec3, Vec4)]
  , fgfeStyledUiQuads :: ![StyledUiQuadGpu]
  , fgfeUiTextLabels :: ![HudTextLabel]
  }
  deriving stock (Eq, Show)

emptyFullGraphicsFrameExtras :: FullGraphicsFrameExtras
emptyFullGraphicsFrameExtras =
  FullGraphicsFrameExtras Nothing Nothing Nothing Nothing [] [] [] [] [] []

applyFullGfxFrameExtras ::
  FullGraphicsRuntime ->
  FullGraphicsFrameExtras ->
  ShowcaseFrameInputs ->
  IO ShowcaseFrameInputs
applyFullGfxFrameExtras rt ex fi = do
  mapM_ (uploadFullGfxParticles rt) ex.fgfeParticles
  mapM_ (uploadFullGfxRibbonVerts rt) ex.fgfeRibbonVerts
  writeIORef rt.fgrHandles.fghUiPending (ex.fgfeStyledUiQuads, ex.fgfeUiTextLabels)
  pure
    fi
      { sfiCurrBones = fromMaybe fi.sfiCurrBones ex.fgfeCurrBones
      , sfiPrevBones = fromMaybe fi.sfiPrevBones ex.fgfePrevBones
      , sfiDecals = fi.sfiDecals <> ex.fgfeExtraDecals
      , sfiLights = fi.sfiLights <> ex.fgfeExtraLights
      , sfiHudLines = if null ex.fgfeExtraHudLines then fi.sfiHudLines else ex.fgfeExtraHudLines
      , sfiWireSegments = fi.sfiWireSegments <> ex.fgfeExtraWireSegments
      }

writeList :: Storable a => VkContext -> GpuBuffer -> [a] -> IO ()
writeList _ _ [] = pure ()
writeList ctx buf xs = do
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 buf.gbSize zero
  pokeArray (castPtr ptr) xs
  Vk.unmapMemory ctx.vcDevice buf.gbMemory

createFullGraphicsRuntime ::
  RendererConfig ->
  FilePath ->
  Float ->
  UltraShaderBundle ->
  IO (Either Text FullGraphicsRuntime)
createFullGraphicsRuntime cfg projectRoot renderScale sh =
  createFullGraphicsRuntimeWithTerrain cfg projectRoot renderScale sh Nothing

createFullGraphicsRuntimeWithTerrain ::
  RendererConfig ->
  FilePath ->
  Float ->
  UltraShaderBundle ->
  Maybe LoadedMeshData ->
  IO (Either Text FullGraphicsRuntime)
createFullGraphicsRuntimeWithTerrain cfg projectRoot renderScale sh mTerrain = do
  eCtx <- createVkContext cfg [] False
  case eCtx of
    Left err -> pure (Left err)
    Right ctx ->
      Right
        <$> createFullGraphicsRuntimeWithCtxTerrain
          ctx
          True
          projectRoot
          cfg.rcWidth
          cfg.rcHeight
          renderScale
          Vk.FORMAT_B8G8R8A8_UNORM
          sh
          mTerrain

createFullGraphicsRuntimeWithCtx ::
  VkContext ->
  Bool ->
  FilePath ->
  Word32 ->
  Word32 ->
  Float ->
  Vk.Format ->
  UltraShaderBundle ->
  IO FullGraphicsRuntime
createFullGraphicsRuntimeWithCtx ctx ownsCtx projectRoot w h scale fmt sh =
  createFullGraphicsRuntimeWithCtxTerrain ctx ownsCtx projectRoot w h scale fmt sh Nothing

createFullGraphicsRuntimeWithCtxTerrain ::
  VkContext ->
  Bool ->
  FilePath ->
  Word32 ->
  Word32 ->
  Float ->
  Vk.Format ->
  UltraShaderBundle ->
  Maybe LoadedMeshData ->
  IO FullGraphicsRuntime
createFullGraphicsRuntimeWithCtxTerrain ctx ownsCtx projectRoot w h scale fmt sh mTerrain = do
  handles <- createFullGfxHandlesWithTerrain ctx ownsCtx projectRoot w h scale fmt sh mTerrain
  bakedRef <- newIORef False
  fence <- Vk.createFence ctx.vcDevice zero Nothing
  pure (FullGraphicsRuntime handles bakedRef fence)

uploadFullGfxFrameInputs :: FullGraphicsRuntime -> ShowcaseFrameInputs -> IO Bool
uploadFullGfxFrameInputs rt fi = do
  let h = rt.fgrHandles
      ctx = h.fghCtx
  curLut <- readIORef h.fghPostFx.pfrActiveLutPreset
  let wantLut = fi.sfiOptions.uroLutPreset
  when (curLut /= wantLut) $ do
    uploadColorGradeLut32 ctx h.fghPostFx.pfrGradeLut3d wantLut
    writeIORef h.fghPostFx.pfrActiveLutPreset wantLut
  let csm = buildTexelSnappedCsmCascades fi.sfiSunDir fi.sfiCamWorldPos 0.2 140.0 0.72 1024
      (stdDraws, otherDraws) = partitionShowcaseDraws fi.sfiDraws
      orderedDraws = stdDraws <> otherDraws
      insts = buildInstanceDataList h.fghMeshes orderedDraws
      mats = buildMaterialDataList fi.sfiMaterials
  lutsBaked <- readIORef rt.fgrLutsBaked
  histValid <- readIORef h.fghPostFx.pfrHistoryValid
  let hasHist = lutsBaked && histValid
  uploadBindlessFrameData
    ctx
    h.fghBindless
    (buildFrameUniform fi h.fghIntW h.fghIntH)
    insts
    mats
    fi.sfiCurrBones
    fi.sfiPrevBones
  writeList ctx h.fghCullCamUbo [buildCullCameraUbo fi]
  writeList ctx h.fghDecalCamUbo [fi.sfiInvViewProjCamRel]
  writeList ctx h.fghDecalSsbo (take 16 fi.sfiDecals)
  writeList
    ctx
    h.fghGiCamUbo
    [GiCameraUbo fi.sfiViewCamRel fi.sfiInvViewProjCamRel fi.sfiViewProjCamRel]
  writeList ctx h.fghClusterCamUbo [buildClusterCameraUbo fi h.fghIntW h.fghIntH]
  writeList ctx h.fghLightSsbo (take 64 fi.sfiLights)
  writeList ctx h.fghLitUbo [buildUltraLightingUbo fi csm h.fghIntW h.fghIntH]
  writeList ctx h.fghFroxelUbo [buildFroxelUltraUbo fi csm hasHist]
  writeList ctx h.fghFogLightSsbo (buildFogLights fi)
  writeList ctx h.fghSkyUbo [buildSkyCompositeUniform fi h.fghIntW h.fghIntH]
  pure lutsBaked

readFullGfxFrameResult :: FullGraphicsRuntime -> ShowcaseFrameInputs -> IO FullGfxFrameResult
readFullGfxFrameResult rt fi = do
  let h = rt.fgrHandles
      dev = h.fghCtx.vcDevice
      (stdDraws, _) = partitionShowcaseDraws fi.sfiDraws
      stdTotal = fromIntegral (length stdDraws) :: Word32
  pCnt <- Vk.mapMemory dev h.fghCountReadback.gbMemory 0 4 zero
  visList <- peekArray 1 (castPtr pCnt :: Ptr Word32)
  Vk.unmapMemory dev h.fghCountReadback.gbMemory
  let vis = case visList of (v : _) -> min stdTotal v; [] -> stdTotal
      culled = stdTotal - vis
  ts <- allocaArray 8 $ \(pTs :: Ptr Word64) -> do
    _ <- Vk.getQueryPoolResults dev h.fghQueryPool 0 8 64 (castPtr pTs) 8 Vk.QUERY_RESULT_64_BIT
    peekArray 8 pTs
  let periodMs = h.fghCtx.vcTimestampPeriodNs / 1.0e6
      delta i j = case (drop i ts, drop j ts) of
        (a : _, b : _) | b >= a -> fromIntegral (b - a) * periodMs
        _ -> 0.0
      timings =
        if length ts >= 8
          then
            FullGfxPassTimings
              (delta 0 7)
              (delta 0 1)
              (delta 1 2)
              (delta 2 3)
              (delta 3 4)
              (delta 4 5)
              (delta 5 6)
              (delta 6 7)
          else emptyPassTimings
  pure (FullGfxFrameResult timings vis stdTotal culled)

renderFullGfxFrame ::
  FullGraphicsRuntime ->
  ShowcaseFrameInputs ->
  FullGfxOutput ->
  IO FullGfxFrameResult
renderFullGfxFrame rt fi output = do
  let h = rt.fgrHandles
      ctx = h.fghCtx
      dev = ctx.vcDevice
  lutsBaked <- uploadFullGfxFrameInputs rt fi
  Vk.resetFences dev (V.singleton rt.fgrInFlightFence)
  let alloc =
        zero
          { Vk.commandPool = ctx.vcCommandPool
          , Vk.level = Vk.COMMAND_BUFFER_LEVEL_PRIMARY
          , Vk.commandBufferCount = 1
          }
  cmds <- Vk.allocateCommandBuffers dev alloc
  let cmd = V.head cmds
  Vk.beginCommandBuffer cmd (zero {Vk.flags = Vk.COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT})
  recordFullGfxUltraFrame cmd h fi lutsBaked output
  Vk.endCommandBuffer cmd
  let sub :: Vk.SubmitInfo '[]
      sub = zero {Vk.commandBuffers = V.singleton (Vk.commandBufferHandle cmd)}
  Vk.queueSubmit ctx.vcGraphicsQueue (V.singleton (SomeStruct sub)) rt.fgrInFlightFence
  _ <- Vk.waitForFences dev (V.singleton rt.fgrInFlightFence) True maxBound
  Vk.freeCommandBuffers dev ctx.vcCommandPool cmds
  writeIORef rt.fgrLutsBaked True
  readFullGfxFrameResult rt fi

readbackFullGfxRgba :: FullGraphicsRuntime -> IO (VS.Vector Word8)
readbackFullGfxRgba rt = do
  let h = rt.fgrHandles
  readbackImageRaw h.fghCtx h.fghPostFx.pfrLdrFinal Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL 4

readbackFullGfxPng :: FullGraphicsRuntime -> FilePath -> IO ()
readbackFullGfxPng rt outPng = do
  let h = rt.fgrHandles
  rgba <- readbackFullGfxRgba rt
  BS.writeFile outPng (encodeRgba8Png h.fghDispW h.fghDispH rgba)

readFullGfxValidationCounters :: FullGraphicsRuntime -> IO ValidationCounters
readFullGfxValidationCounters rt = readValidationCounters rt.fgrHandles.fghCtx

resetFullGfxTemporalHistory :: FullGraphicsRuntime -> IO ()
resetFullGfxTemporalHistory rt = do
  let h = rt.fgrHandles
      ctx = h.fghCtx
      pfx = h.fghPostFx
  Vk.deviceWaitIdle ctx.vcDevice
  writeIORef pfx.pfrHistoryValid False
  writeIORef pfx.pfrPingPong False
  resetPostFxExposure ctx pfx
  resetParticlesBuffer ctx h.fghParticlesOverlay

uploadFullGfxParticles :: FullGraphicsRuntime -> [GpuParticle] -> IO ()
uploadFullGfxParticles rt = uploadCustomParticles rt.fgrHandles.fghCtx rt.fgrHandles.fghParticlesOverlay

uploadFullGfxRibbonVerts :: FullGraphicsRuntime -> [FxVertex] -> IO ()
uploadFullGfxRibbonVerts rt = uploadRibbonVertices rt.fgrHandles.fghCtx rt.fgrHandles.fghParticlesOverlay

destroyFullGraphicsRuntime :: FullGraphicsRuntime -> IO ()
destroyFullGraphicsRuntime rt = do
  let dev = rt.fgrHandles.fghCtx.vcDevice
  Vk.deviceWaitIdle dev
  Vk.destroyFence dev rt.fgrInFlightFence Nothing
  destroyFullGfxHandles rt.fgrHandles
