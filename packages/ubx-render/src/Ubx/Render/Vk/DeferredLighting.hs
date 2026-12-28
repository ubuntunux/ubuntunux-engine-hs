{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Complete Phase 7-C Deferred Lighting Runner (`Decals`, `Dynamic Cubemap IBL`,
-- `GTAO/Bent-Normal`, `SSR`, `SSGI`, and `Multi-Light Deferred PBR Composite`).
module Ubx.Render.Vk.DeferredLighting
  ( DeferredPassReport (..)
  , DeferredLightingPass (..)
  , createDeferredLightingPass
  , appendDeferredMesh
  , registerDeferredTexture
  , executeDeferredScene
  , destroyDeferredLightingPass
  )
where

import Control.Monad (when)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (castFloatToWord32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Mat4, Vec4, mat4Identity)
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.MeshAssets (LoadedMeshData)
import Ubx.Render.Passes.DeferredLight
  ( DeferredDecalGpu
  , DeferredLightingUniform
  , LightDataGpu
  , ScreenSpaceGiConfig (..)
  )
import Ubx.Render.Phase7bShaders (Phase7bCoreBinaries (..))
import Ubx.Render.Phase7cShaders (Phase7cCoreBinaries (..))
import Ubx.Render.Types (ValidationCounters (..))
import Ubx.Render.Vk.Arena
  ( GeometryArena (..)
  , MeshArenaSlice
  , appendMeshToArena
  , createGeometryArena
  , destroyGeometryArena
  )
import Ubx.Render.Vk.Bindless
  ( GBufferPushConstants (..)
  , GlobalBindlessTable (..)
  , GlobalFrameUniform (..)
  , InstanceDataGpu
  , MaterialDataGpu
  , createGlobalBindlessTable
  , destroyGlobalBindlessTable
  , registerBindlessTexture
  , uploadBindlessFrameData
  )
import Ubx.Render.Vk.ComputeStage (dispatchComputeWords)
import Ubx.Render.Vk.Context (VkContext (..), readValidationCounters)
import Ubx.Render.Vk.DeferredSetup
  ( DeferredComputeResources (..)
  , GiCameraUbo (..)
  , barrierColor2
  , createDeferredComputeResources
  , destroyDeferredComputeResources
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
import Ubx.Render.Vk.IblProbe
  ( DynamicCubemapIbl
  , createDynamicCubemapIbl
  , destroyDynamicCubemapIbl
  , recordUpdateIbl
  )
import Ubx.Render.Vk.Indirect
  ( HiZIndirectCuller (..)
  , createHiZIndirectCuller
  , destroyHiZIndirectCuller
  , readbackVisibleCount
  , recordCullInstances
  , recordDrawIndexedIndirect
  , recordGenerateMinZ
  )
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

data DeferredPassReport = DeferredPassReport
  { dprWidth :: !Word32
  , dprHeight :: !Word32
  , dprTotalInstances :: !Word32
  , dprVisibleInstances :: !Word32
  , dprDecalCount :: !Word32
  , dprLightCount :: !Word32
  , dprSkyBlendRatio :: !Float
  , dprTotalGpuMs :: !Double
  , dprVvlErrors :: !Int
  , dprVvlWarnings :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DeferredPassReport where
  toJSON r =
    object
      [ "width" .= r.dprWidth
      , "height" .= r.dprHeight
      , "total_instances" .= r.dprTotalInstances
      , "visible_instances" .= r.dprVisibleInstances
      , "decal_count" .= r.dprDecalCount
      , "light_count" .= r.dprLightCount
      , "sky_blend_ratio" .= r.dprSkyBlendRatio
      , "total_gpu_ms" .= r.dprTotalGpuMs
      , "vvl_errors" .= r.dprVvlErrors
      , "vvl_warnings" .= r.dprVvlWarnings
      ]

data DeferredLightingPass = DeferredLightingPass
  { dlpCtx :: !VkContext
  , dlpBindless :: !GlobalBindlessTable
  , dlpArena :: !GeometryArena
  , dlpCuller :: !HiZIndirectCuller
  , dlpTargets :: !GBufferTargets
  , dlpStandardPipe :: !GBufferPipeline
  , dlpIbl :: !DynamicCubemapIbl
  , dlpCompute :: !DeferredComputeResources
  }

createDeferredLightingPass ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  Int ->
  Int ->
  Phase7bCoreBinaries ->
  Phase7cCoreBinaries ->
  IO DeferredLightingPass
createDeferredLightingPass ctx w h maxInst maxDecals maxLights b7b b7c = do
  bindless <- createGlobalBindlessTable ctx maxInst 32 64
  arena <- createGeometryArena ctx 131072 262144
  culler <- createHiZIndirectCuller ctx w h maxInst b7b.p7bGenerateMinZ b7b.p7bHizCull
  targets <- createGBufferTargets ctx w h
  stdPipe <- createGBufferPipe ctx.vcDevice bindless.gbtSetLayout b7b.p7bStandard
  ibl <-
    createDynamicCubemapIbl
      ctx
      64
      32
      64
      b7c.p7cBlendCube
      b7c.p7cConvolveCube
      b7c.p7cPrefilterCube
  comp <- createDeferredComputeResources ctx w h maxDecals maxLights targets ibl b7c
  pure (DeferredLightingPass ctx bindless arena culler targets stdPipe ibl comp)

appendDeferredMesh :: DeferredLightingPass -> LoadedMeshData -> IO MeshArenaSlice
appendDeferredMesh pass = appendMeshToArena pass.dlpCtx pass.dlpArena

registerDeferredTexture :: DeferredLightingPass -> Word32 -> Word32 -> ByteString -> IO Word32
registerDeferredTexture pass = registerBindlessTexture pass.dlpCtx pass.dlpBindless

writeStorable :: Storable a => VkContext -> GpuBuffer -> [a] -> IO ()
writeStorable _ _ [] = pure ()
writeStorable ctx buf xs = do
  ptr <- Vk.mapMemory ctx.vcDevice buf.gbMemory 0 buf.gbSize zero
  pokeArray (castPtr ptr) xs
  Vk.unmapMemory ctx.vcDevice buf.gbMemory

opaqueAlpha :: VS.Vector Word8 -> VS.Vector Word8
opaqueAlpha = VS.imap (\i x -> if i `mod` 4 == 3 then 255 else x)

premulGtaoAlpha :: VS.Vector Word8 -> VS.Vector Word8
premulGtaoAlpha v =
  let pxCount = VS.length v `div` 4
      gen j =
        let i = j `div` 4
            c = j `mod` 4
            ao = fromIntegral (v VS.! (i * 4 + 3)) :: Int
         in if c == 3
              then 255
              else fromIntegral ((fromIntegral (v VS.! j) * ao) `div` 255)
   in VS.generate (pxCount * 4) gen

executeDeferredScene ::
  DeferredLightingPass ->
  GlobalFrameUniform ->
  [InstanceDataGpu] ->
  [MaterialDataGpu] ->
  (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4) ->
  Mat4 ->
  [DeferredDecalGpu] ->
  [LightDataGpu] ->
  DeferredLightingUniform ->
  ScreenSpaceGiConfig ->
  Float ->
  Word32 ->
  IO (DeferredPassReport, [(Text, ByteString)], VS.Vector Word8)
executeDeferredScene pass frame insts mats planes invVp decals lights litU giCfg skyBlend frameIdx = do
  let ctx = pass.dlpCtx
      t = pass.dlpTargets
      c = pass.dlpCompute
      w = t.gbtWidth
      h = t.gbtHeight
      wf = fromIntegral w :: Float
      hf = fromIntegral h :: Float
      iwf = 1.0 / wf
      ihf = 1.0 / hf
      instCount = fromIntegral (length insts) :: Word32
      decalCount = fromIntegral (length decals) :: Word32
      lightCount = fromIntegral (length lights) :: Word32
  uploadBindlessFrameData ctx pass.dlpBindless frame insts mats [mat4Identity] [mat4Identity]
  writeStorable ctx c.dcrDecalCamUbo [invVp]
  writeStorable ctx c.dcrDecalSsbo decals
  writeStorable ctx c.dcrGiCamUbo [GiCameraUbo frame.gfuViewCamRel invVp frame.gfuViewProjCamRel]
  writeStorable ctx c.dcrLitUbo [litU]
  writeStorable ctx c.dcrLightSsbo lights

  t0 <- getMonotonicTimeNSec
  oneShotGb ctx $ \cmd -> do
    recordCullInstances
      ctx.vcDevice
      pass.dlpCuller
      cmd
      pass.dlpBindless.gbtInstanceSsbo.gbBuffer
      instCount
      planes
      0.2
      False
    mapM_
      ( \img ->
          barrierColor2
            cmd
            img.giImage
            Vk.IMAGE_LAYOUT_UNDEFINED
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
      )
      [t.gbtRt0Albedo, t.gbtRt1Material, t.gbtRt2Normal, t.gbtRt3Velocity]
    cmdImageBarrier2Ex
      cmd
      t.gbtDepth.giImage
      Vk.IMAGE_ASPECT_DEPTH_BIT
      0
      1
      0
      1
      Vk.QUEUE_FAMILY_IGNORED
      Vk.QUEUE_FAMILY_IGNORED
      Vk.IMAGE_LAYOUT_UNDEFINED
      Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
      Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
      zero
      (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT)
      Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    let mkAtt view =
          SomeStruct
            ( zero
                { Vk13.imageView = view
                , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
                , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
                , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
                , Vk13.clearValue = Vk.Color (Vk.Float32 0 0 0 0)
                } ::
                Vk13.RenderingAttachmentInfo '[]
            )
        dAtt :: Vk13.RenderingAttachmentInfo '[]
        dAtt =
          zero
            { Vk13.imageView = t.gbtDepth.giView
            , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
            , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
            , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
            , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
            }
        rInfo :: Vk13.RenderingInfo '[]
        rInfo =
          zero
            { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)
            , Vk13.layerCount = 1
            , Vk13.colorAttachments =
                V.fromList
                  [ mkAtt t.gbtRt0Albedo.giView
                  , mkAtt t.gbtRt1Material.giView
                  , mkAtt t.gbtRt2Normal.giView
                  , mkAtt t.gbtRt3Velocity.giView
                  ]
            , Vk13.depthAttachment = Just (SomeStruct dAtt)
            }
        gbPc = GBufferPushConstants 0 frameIdx 0.0 0.0
    Vk13.cmdBeginRendering cmd rInfo
    Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 wf hf 0.0 1.0))
    Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)))
    Vk.cmdBindVertexBuffers cmd 0 (V.singleton pass.dlpArena.gaVertexBuffer.gbBuffer) (V.singleton 0)
    Vk.cmdBindIndexBuffer cmd pass.dlpArena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pass.dlpStandardPipe.gbpPipeline
    Vk.cmdBindDescriptorSets
      cmd
      Vk.PIPELINE_BIND_POINT_GRAPHICS
      pass.dlpStandardPipe.gbpLayout
      0
      (V.singleton pass.dlpBindless.gbtDescSet)
      V.empty
    with gbPc $ \p ->
      Vk.cmdPushConstants
        cmd
        pass.dlpStandardPipe.gbpLayout
        (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
        0
        16
        (castPtr p)
    recordDrawIndexedIndirect pass.dlpCuller cmd instCount
    Vk13.cmdEndRendering cmd
    recordGenerateMinZ ctx.vcDevice pass.dlpCuller cmd t.gbtDepth
    let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
        rw = Vk13.ACCESS_2_SHADER_READ_BIT .|. Vk13.ACCESS_2_SHADER_WRITE_BIT
    barrierColor2
      cmd
      t.gbtRt2Normal.giImage
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.ACCESS_2_SHADER_READ_BIT
      comp
    barrierColor2
      cmd
      t.gbtRt0Albedo.giImage
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      rw
      comp
    barrierColor2
      cmd
      t.gbtRt1Material.giImage
      Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      rw
      comp
    when (decalCount > 0) $
      dispatchComputeWords
        cmd
        c.dcrDecalStage
        [ castFloatToWord32 wf
        , castFloatToWord32 hf
        , castFloatToWord32 iwf
        , castFloatToWord32 ihf
        , decalCount
        , 0
        , 0
        , 0
        ]
        w
        h
    barrierColor2
      cmd
      t.gbtRt0Albedo.giImage
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.ACCESS_2_SHADER_READ_BIT
      comp
    barrierColor2
      cmd
      t.gbtRt1Material.giImage
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk13.ACCESS_2_SHADER_READ_BIT
      comp
    recordUpdateIbl pass.dlpIbl cmd skyBlend 0.35
    mapM_
      ( \img ->
          barrierColor2
            cmd
            img.giImage
            Vk.IMAGE_LAYOUT_UNDEFINED
            Vk.IMAGE_LAYOUT_GENERAL
            Vk13.ACCESS_2_SHADER_WRITE_BIT
            comp
      )
      [c.dcrGtaoImg, c.dcrSsrImg, c.dcrSsgiImg, c.dcrLitImg]
    let f = castFloatToWord32
        scr = [f wf, f hf, f iwf, f ihf]
        fiF = f (fromIntegral frameIdx)
    dispatchComputeWords
      cmd
      c.dcrGtaoStage
      (scr <> [f giCfg.ssgiGtaoRadiusM, f giCfg.ssgiGtaoPower, f giCfg.ssgiGtaoBias, fiF])
      w
      h
    dispatchComputeWords
      cmd
      c.dcrSsrStage
      ( scr
          <> [ f giCfg.ssgiSsrMaxDistanceM
             , f giCfg.ssgiSsrThicknessM
             , f giCfg.ssgiSsrRoughnessCutoff
             , f giCfg.ssgiSsrIntensity
             ]
      )
      w
      h
    dispatchComputeWords
      cmd
      c.dcrSsgiStage
      (scr <> [f giCfg.ssgiRadiusM, f giCfg.ssgiIntensity, f giCfg.ssgiThicknessM, fiF])
      w
      h
    mapM_
      ( \img ->
          barrierColor2
            cmd
            img.giImage
            Vk.IMAGE_LAYOUT_GENERAL
            Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
            Vk13.ACCESS_2_SHADER_READ_BIT
            comp
      )
      [c.dcrGtaoImg, c.dcrSsrImg, c.dcrSsgiImg]
    dispatchComputeWords cmd c.dcrLitStage [] w h
  t1 <- getMonotonicTimeNSec

  visible <- readbackVisibleCount ctx pass.dlpCuller
  litRgba <- readbackImageRaw ctx c.dcrLitImg Vk.IMAGE_LAYOUT_GENERAL 4
  gtaoRaw <- readbackImageRaw ctx c.dcrGtaoImg Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL 4
  ssrRaw <- readbackImageRaw ctx c.dcrSsrImg Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL 4
  ssgiRaw <- readbackImageRaw ctx c.dcrSsgiImg Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL 4
  vc <- readValidationCounters ctx
  let report =
        DeferredPassReport
          { dprWidth = w
          , dprHeight = h
          , dprTotalInstances = instCount
          , dprVisibleInstances = visible
          , dprDecalCount = decalCount
          , dprLightCount = lightCount
          , dprSkyBlendRatio = skyBlend
          , dprTotalGpuMs = fromIntegral (t1 - t0) / 1.0e6
          , dprVvlErrors = fromIntegral vc.vcErrors
          , dprVvlWarnings = fromIntegral vc.vcWarnings
          }
      aovs =
        [ ("lit_final.png", encodeRgba8Png w h litRgba)
        , ("gtao_bent_normal.png", encodeRgba8Png w h (premulGtaoAlpha gtaoRaw))
        , ("ssr.png", encodeRgba8Png w h (opaqueAlpha ssrRaw))
        , ("ssgi.png", encodeRgba8Png w h (opaqueAlpha ssgiRaw))
        ]
  pure (report, aovs, litRgba)

destroyDeferredLightingPass :: DeferredLightingPass -> IO ()
destroyDeferredLightingPass pass = do
  let ctx = pass.dlpCtx
      dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  destroyDeferredComputeResources ctx pass.dlpCompute
  destroyDynamicCubemapIbl ctx pass.dlpIbl
  Vk.destroyPipeline dev pass.dlpStandardPipe.gbpPipeline Nothing
  Vk.destroyPipelineLayout dev pass.dlpStandardPipe.gbpLayout Nothing
  destroyGBufferTargets ctx pass.dlpTargets
  destroyHiZIndirectCuller ctx pass.dlpCuller
  destroyGeometryArena ctx pass.dlpArena
  destroyGlobalBindlessTable ctx pass.dlpBindless
