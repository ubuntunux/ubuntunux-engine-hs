{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Complete Phase 7-D Environment Runner: Bruneton Atmosphere (3 LUTs), 3D Froxel Fog,
-- Shared-Memory FFT Ocean, unified `water_surface.slang`, and `forward_stylized_fx.slang`.
module Ubx.Render.Vk.EnvScenePass
  ( EnvironmentPassReport (..)
  , EnvironmentScenePass (..)
  , createEnvironmentScenePass
  , appendEnvMesh
  , executeEnvironmentScene
  , destroyEnvironmentScenePass
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Ubx.Core.Math (Mat4, Vec3 (..), Vec4 (..), mat4Identity)
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.MeshAssets (LoadedMeshData)
import Ubx.Render.Passes.Environment
  ( AtmosphereParams (..)
  , FroxelFogConfig (..)
  , OceanWaterConfig (..)
  )
import Ubx.Render.Phase7bShaders (Phase7bCoreBinaries (..))
import Ubx.Render.Phase7dShaders (Phase7dCoreBinaries (..))
import Ubx.Render.Types (ValidationCounters (..))
import Ubx.Render.Vk.Arena
  ( GeometryArena (..)
  , MeshArenaSlice (..)
  , appendMeshToArena
  , createGeometryArena
  , destroyGeometryArena
  )
import Ubx.Render.Vk.Bindless
  ( GlobalBindlessTable (..)
  , GlobalFrameUniform (..)
  , InstanceDataGpu
  , MaterialDataGpu
  , createGlobalBindlessTable
  , destroyGlobalBindlessTable
  , uploadBindlessFrameData
  )
import Ubx.Render.Vk.Context (VkContext (..), readValidationCounters)
import Ubx.Render.Vk.EnvSceneRecord
  ( recordComputeEnv
  , recordOpaqueCraterPass
  , recordTranslucentPass
  )
import Ubx.Render.Vk.EnvSceneSetup
  ( EnvGpuResources (..)
  , FogLightGpu (..)
  , SkyCompositeUniform (..)
  , TranslucentDrawRef (..)
  , createEnvGpuResources
  , destroyEnvGpuResources
  )
import Ubx.Render.Vk.GBufferTargets
  ( GBufferPipeline (..)
  , GBufferTargets (..)
  , createGBufferPipe
  , createGBufferTargets
  , destroyGBufferTargets
  , oneShotGb
  , readbackImageRaw
  )
import Ubx.Render.Vk.Resources (GpuImage (giView), uploadBufferBytes)
import Ubx.Render.Vk.VolumeImage (decodeRgba16fToSrgbRgba8, readbackVolumeSliceRgba8)
import Vulkan.Core10 qualified as Vk

data EnvironmentPassReport = EnvironmentPassReport
  { eprWidth :: !Word32
  , eprHeight :: !Word32
  , eprOpaqueDraws :: !Int
  , eprWaterDraws :: !Int
  , eprFxDraws :: !Int
  , eprFogEnabled :: !Bool
  , eprTotalGpuMs :: !Double
  , eprVvlErrors :: !Int
  , eprVvlWarnings :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON EnvironmentPassReport where
  toJSON r =
    object
      [ "width" .= r.eprWidth
      , "height" .= r.eprHeight
      , "opaque_draws" .= r.eprOpaqueDraws
      , "water_draws" .= r.eprWaterDraws
      , "fx_draws" .= r.eprFxDraws
      , "fog_enabled" .= r.eprFogEnabled
      , "total_gpu_ms" .= r.eprTotalGpuMs
      , "vvl_errors" .= r.eprVvlErrors
      , "vvl_warnings" .= r.eprVvlWarnings
      ]

data EnvironmentScenePass = EnvironmentScenePass
  { espCtx :: !VkContext
  , espBindless :: !GlobalBindlessTable
  , espArena :: !GeometryArena
  , espTargets :: !GBufferTargets
  , espGbufPipe :: !GBufferPipeline
  , espEnv :: !EnvGpuResources
  }

createEnvironmentScenePass ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  Phase7bCoreBinaries ->
  Phase7dCoreBinaries ->
  IO EnvironmentScenePass
createEnvironmentScenePass ctx w h maxInst b7b b7d = do
  bindless <- createGlobalBindlessTable ctx maxInst 32 64
  arena <- createGeometryArena ctx 131072 262144
  targets <- createGBufferTargets ctx w h
  gbufPipe <- createGBufferPipe ctx.vcDevice bindless.gbtSetLayout b7b.p7bStandard
  env <-
    createEnvGpuResources
      ctx
      w
      h
      bindless.gbtSetLayout
      targets.gbtDepth.giView
      targets.gbtRt0Albedo.giView
      targets.gbtRt2Normal.giView
      b7d
  pure (EnvironmentScenePass ctx bindless arena targets gbufPipe env)

appendEnvMesh :: EnvironmentScenePass -> LoadedMeshData -> IO MeshArenaSlice
appendEnvMesh pass = appendMeshToArena pass.espCtx pass.espArena

executeEnvironmentScene ::
  EnvironmentScenePass ->
  GlobalFrameUniform ->
  [InstanceDataGpu] ->
  [MaterialDataGpu] ->
  [TranslucentDrawRef] ->
  [TranslucentDrawRef] ->
  [TranslucentDrawRef] ->
  Mat4 ->
  AtmosphereParams ->
  FroxelFogConfig ->
  OceanWaterConfig ->
  Float ->
  Bool ->
  IO (EnvironmentPassReport, VS.Vector Word8, [(Text, ByteString)])
executeEnvironmentScene pass frame instances mats opaqueDraws waterDraws fxDraws invVp atmo fog ocean timeSec captureLuts = do
  let ctx = pass.espCtx
      t = pass.espTargets
      e = pass.espEnv
      w = t.gbtWidth
      h = t.gbtHeight
      Vec3 sx sy sz = atmo.apSunDir
      Vec3 mnx mny mnz = atmo.apMoonDir
  uploadBindlessFrameData ctx pass.espBindless frame instances mats [mat4Identity] [mat4Identity]
  let skyU =
        SkyCompositeUniform
          { scuInvViewProjCamRel = invVp
          , scuSunDirIntensity = Vec4 sx sy sz atmo.apSunIntensity
          , scuMoonDirIntensity = Vec4 mnx mny mnz atmo.apMoonIntensity
          , scuSkyParams =
              Vec4 atmo.apCloudCoverage atmo.apExposure timeSec (if fog.ffcEnabled then 1.0 else 0.0)
          , scuScreenSizeInv = frame.gfuScreenSizeInv
          , scuCameraParams = Vec4 0.2 160.0 atmo.apAerialPerspectiveScale atmo.apMieG
          }
  with skyU $ \ptr -> do
    bs <- BS.packCStringLen (castPtr ptr, 144)
    uploadBufferBytes ctx e.egrSkyUbo bs
  let fogLights = [FogLightGpu (Vec4 0.0 2.0 14.0 10.0) (Vec4 1.0 0.55 0.22 1.2)]
  withArray fogLights $ \ptr -> do
    bs <- BS.packCStringLen (castPtr ptr, 32)
    uploadBufferBytes ctx e.egrFogLightsSsbo bs

  t0 <- getMonotonicTimeNSec
  oneShotGb ctx $ \cmd -> do
    recordOpaqueCraterPass cmd t pass.espGbufPipe pass.espBindless.gbtDescSet pass.espArena opaqueDraws
    recordComputeEnv cmd t e atmo fog ocean timeSec
    recordTranslucentPass cmd t e pass.espBindless.gbtDescSet pass.espArena waterDraws fxDraws
  t1 <- getMonotonicTimeNSec
  let totalMs = fromIntegral (t1 - t0) / 1.0e6

  let vecToBs :: VS.Vector Word8 -> ByteString
      vecToBs v = BS.pack (VS.toList v)
      bsToVec :: ByteString -> VS.Vector Word8
      bsToVec bs = VS.generate (BS.length bs) (BS.index bs)
  hdrRaw <- readbackImageRaw ctx e.egrHdrMain Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL 8
  let rgba8 = bsToVec (decodeRgba16fToSrgbRgba8 (vecToBs hdrRaw) 1.0)
  extras <-
    if not captureLuts
      then pure []
      else do
        let ro = Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
        transRaw <- readbackImageRaw ctx e.egrTransmittanceLut ro 8
        froxRgba <- readbackVolumeSliceRgba8 ctx e.egrFroxelIntegrated 16 ro 2.2
        oceanRaw <- readbackImageRaw ctx e.egrOceanDisp ro 8
        pure
          [
            ( "atmo_transmittance_lut.png"
            , encodeRgba8Png 256 64 (bsToVec (decodeRgba16fToSrgbRgba8 (vecToBs transRaw) 1.5))
            )
          , ("froxel_fog_slice.png", encodeRgba8Png 80 45 (bsToVec froxRgba))
          ,
            ( "fft_ocean_disp_foam.png"
            , encodeRgba8Png 128 128 (bsToVec (decodeRgba16fToSrgbRgba8 (vecToBs oceanRaw) 2.5))
            )
          ]
  vc <- readValidationCounters ctx
  let report =
        EnvironmentPassReport
          { eprWidth = w
          , eprHeight = h
          , eprOpaqueDraws = length opaqueDraws
          , eprWaterDraws = length waterDraws
          , eprFxDraws = length fxDraws
          , eprFogEnabled = fog.ffcEnabled
          , eprTotalGpuMs = totalMs
          , eprVvlErrors = fromIntegral vc.vcErrors
          , eprVvlWarnings = fromIntegral vc.vcWarnings
          }
  pure (report, rgba8, extras)

destroyEnvironmentScenePass :: EnvironmentScenePass -> IO ()
destroyEnvironmentScenePass pass = do
  let ctx = pass.espCtx
      dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  destroyEnvGpuResources ctx pass.espEnv
  Vk.destroyPipeline dev pass.espGbufPipe.gbpPipeline Nothing
  Vk.destroyPipelineLayout dev pass.espGbufPipe.gbpLayout Nothing
  destroyGBufferTargets ctx pass.espTargets
  destroyGeometryArena ctx pass.espArena
  destroyGlobalBindlessTable ctx pass.espBindless
