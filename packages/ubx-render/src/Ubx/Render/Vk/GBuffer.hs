{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Complete Phase 7-B GPU-Driven 4-MRT `G-Buffer` + `Hi-Z` Indirect Draw runner.
module Ubx.Render.Vk.GBuffer
  ( module Ubx.Render.Vk.GBufferTargets
  , GBufferFrameReport (..)
  , GBufferIndirectPass (..)
  , createGBufferIndirectPass
  , appendGBufferMesh
  , registerGBufferTexture
  , executeGBufferAndCaptureAovs
  , destroyGBufferIndirectPass
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec4, mat4Identity)
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.MeshAssets (LoadedMeshData)
import Ubx.Render.Phase7bShaders (Phase7bCoreBinaries (..))
import Ubx.Render.Types (ValidationCounters (..))
import Ubx.Render.Vk.Arena
  ( GeometryArena (..)
  , MeshArenaSlice (..)
  , appendMeshToArena
  , createGeometryArena
  , destroyGeometryArena
  )
import Ubx.Render.Vk.Bindless
  ( GBufferPushConstants (..)
  , GlobalBindlessTable (..)
  , GlobalFrameUniform
  , InstanceDataGpu
  , MaterialDataGpu
  , createGlobalBindlessTable
  , destroyGlobalBindlessTable
  , registerBindlessTexture
  , uploadBindlessFrameData
  )
import Ubx.Render.Vk.Context (VkContext (..), readValidationCounters)
import Ubx.Render.Vk.GBufferTargets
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

data GBufferFrameReport = GBufferFrameReport
  { gfrWidth :: !Word32
  , gfrHeight :: !Word32
  , gfrTotalInstances :: !Word32
  , gfrVisibleInstances :: !Word32
  , gfrIndirectDrawCalls :: !Word32
  , gfrUsedIndirectCount :: !Bool
  , gfrBindlessEnabled :: !Bool
  , gfrNonZeroVelocityPixels :: !Int
  , gfrMaxVelocityMagnitude :: !Float
  , gfrTotalGpuMs :: !Double
  , gfrVvlErrors :: !Int
  , gfrVvlWarnings :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON GBufferFrameReport where
  toJSON r =
    object
      [ "width" .= r.gfrWidth
      , "height" .= r.gfrHeight
      , "total_instances" .= r.gfrTotalInstances
      , "visible_instances" .= r.gfrVisibleInstances
      , "indirect_draw_calls" .= r.gfrIndirectDrawCalls
      , "used_indirect_count" .= r.gfrUsedIndirectCount
      , "bindless_enabled" .= r.gfrBindlessEnabled
      , "non_zero_velocity_pixels" .= r.gfrNonZeroVelocityPixels
      , "max_velocity_magnitude" .= r.gfrMaxVelocityMagnitude
      , "total_gpu_ms" .= r.gfrTotalGpuMs
      , "vvl_errors" .= r.gfrVvlErrors
      , "vvl_warnings" .= r.gfrVvlWarnings
      ]

data GBufferIndirectPass = GBufferIndirectPass
  { gipCtx :: !VkContext
  , gipBindless :: !GlobalBindlessTable
  , gipArena :: !GeometryArena
  , gipCuller :: !HiZIndirectCuller
  , gipTargets :: !GBufferTargets
  , gipStandardPipe :: !GBufferPipeline
  , gipFoliagePipe :: !GBufferPipeline
  }

createGBufferIndirectPass ::
  VkContext ->
  Word32 ->
  Word32 ->
  Int ->
  Int ->
  Phase7bCoreBinaries ->
  IO GBufferIndirectPass
createGBufferIndirectPass ctx w h maxInst maxMat bins = do
  bindless <- createGlobalBindlessTable ctx maxInst maxMat 256
  arena <- createGeometryArena ctx 131072 262144
  culler <- createHiZIndirectCuller ctx w h maxInst bins.p7bGenerateMinZ bins.p7bHizCull
  targets <- createGBufferTargets ctx w h
  stdPipe <- createGBufferPipe ctx.vcDevice bindless.gbtSetLayout bins.p7bStandard
  folPipe <- createGBufferPipe ctx.vcDevice bindless.gbtSetLayout bins.p7bFoliage
  pure (GBufferIndirectPass ctx bindless arena culler targets stdPipe folPipe)

appendGBufferMesh :: GBufferIndirectPass -> LoadedMeshData -> IO MeshArenaSlice
appendGBufferMesh pass = appendMeshToArena pass.gipCtx pass.gipArena

registerGBufferTexture :: GBufferIndirectPass -> Word32 -> Word32 -> ByteString -> IO Word32
registerGBufferTexture pass = registerBindlessTexture pass.gipCtx pass.gipBindless

executeGBufferAndCaptureAovs ::
  GBufferIndirectPass ->
  GlobalFrameUniform ->
  [InstanceDataGpu] ->
  [MaterialDataGpu] ->
  (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4) ->
  Float ->
  Word32 ->
  Maybe (MeshArenaSlice, Word32) ->
  IO (GBufferFrameReport, [(Text, ByteString)])
executeGBufferAndCaptureAovs pass frame insts mats planes nearPlane frameIdx mFoliage = do
  let ctx = pass.gipCtx
      t = pass.gipTargets
      w = t.gbtWidth
      h = t.gbtHeight
      instCount = fromIntegral (length insts) :: Word32
  uploadBindlessFrameData ctx pass.gipBindless frame insts mats [mat4Identity] [mat4Identity]
  t0 <- getMonotonicTimeNSec
  oneShotGb ctx $ \cmd -> do
    recordCullInstances
      ctx.vcDevice
      pass.gipCuller
      cmd
      pass.gipBindless.gbtInstanceSsbo.gbBuffer
      instCount
      planes
      nearPlane
      False
    mapM_
      ( \img ->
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
            Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
            Vk13.PIPELINE_STAGE_2_TOP_OF_PIPE_BIT
            zero
            Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
            Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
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
                , Vk13.clearValue = Vk.Color (Vk.Float32 0.0 0.0 0.0 0.0)
                } ::
                Vk13.RenderingAttachmentInfo '[]
            )
        depthAtt :: Vk13.RenderingAttachmentInfo '[]
        depthAtt =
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
            , Vk13.depthAttachment = Just (SomeStruct depthAtt)
            }
        pc = GBufferPushConstants 0 frameIdx 0.0 0.0
    Vk13.cmdBeginRendering cmd rInfo
    Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral h) 0.0 1.0))
    Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) (Vk.Extent2D w h)))
    Vk.cmdBindVertexBuffers cmd 0 (V.singleton pass.gipArena.gaVertexBuffer.gbBuffer) (V.singleton 0)
    Vk.cmdBindIndexBuffer cmd pass.gipArena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
    Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pass.gipStandardPipe.gbpPipeline
    Vk.cmdBindDescriptorSets
      cmd
      Vk.PIPELINE_BIND_POINT_GRAPHICS
      pass.gipStandardPipe.gbpLayout
      0
      (V.singleton pass.gipBindless.gbtDescSet)
      V.empty
    with pc $ \p ->
      Vk.cmdPushConstants
        cmd
        pass.gipStandardPipe.gbpLayout
        (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
        0
        16
        (castPtr p)
    recordDrawIndexedIndirect pass.gipCuller cmd instCount
    case mFoliage of
      Nothing -> pure ()
      Just (slice, folIdx) -> do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pass.gipFoliagePipe.gbpPipeline
        Vk.cmdBindDescriptorSets
          cmd
          Vk.PIPELINE_BIND_POINT_GRAPHICS
          pass.gipFoliagePipe.gbpLayout
          0
          (V.singleton pass.gipBindless.gbtDescSet)
          V.empty
        with pc $ \p ->
          Vk.cmdPushConstants
            cmd
            pass.gipFoliagePipe.gbpLayout
            (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
            0
            16
            (castPtr p)
        Vk.cmdDrawIndexed cmd slice.masIndexCount 1 slice.masFirstIndex slice.masVertexOffset folIdx
    Vk13.cmdEndRendering cmd
    recordGenerateMinZ ctx.vcDevice pass.gipCuller cmd t.gbtDepth
  t1 <- getMonotonicTimeNSec
  visible <- readbackVisibleCount ctx pass.gipCuller
  rawAlb <- readbackImageRaw ctx t.gbtRt0Albedo Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL 4
  rawMat <- readbackImageRaw ctx t.gbtRt1Material Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL 4
  rawNrm <- readbackImageRaw ctx t.gbtRt2Normal Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL 4
  rawVel <- readbackImageRaw ctx t.gbtRt3Velocity Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL 4
  rawHiz <- readbackImageRaw ctx pass.gipCuller.hizPyramid Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL 4
  let (velRgba, nzVel, maxVel) = decodeVelocityRg16fToRgba8 rawVel
      hizRgba = decodeR32fToRgba8 rawHiz
      hw = pass.gipCuller.hizPyramid.giWidth
      hh = pass.gipCuller.hizPyramid.giHeight
  vc <- readValidationCounters ctx
  let report =
        GBufferFrameReport
          { gfrWidth = w
          , gfrHeight = h
          , gfrTotalInstances = instCount
          , gfrVisibleInstances = visible
          , gfrIndirectDrawCalls = 1
          , gfrUsedIndirectCount = pass.gipCuller.hizUseIndirectCount
          , gfrBindlessEnabled = ctx.vcBindlessSupported
          , gfrNonZeroVelocityPixels = nzVel
          , gfrMaxVelocityMagnitude = maxVel
          , gfrTotalGpuMs = fromIntegral (t1 - t0) / 1.0e6
          , gfrVvlErrors = fromIntegral vc.vcErrors
          , gfrVvlWarnings = fromIntegral vc.vcWarnings
          }
      aovs =
        [ ("gbuf_albedo.png", encodeRgba8Png w h rawAlb)
        , ("gbuf_material.png", encodeRgba8Png w h rawMat)
        , ("gbuf_normal.png", encodeRgba8Png w h rawNrm)
        , ("gbuf_velocity.png", encodeRgba8Png w h velRgba)
        , ("hiz_mip0.png", encodeRgba8Png hw hh hizRgba)
        ]
  pure (report, aovs)

destroyGBufferIndirectPass :: GBufferIndirectPass -> IO ()
destroyGBufferIndirectPass pass = do
  let ctx = pass.gipCtx
      dev = ctx.vcDevice
  Vk.deviceWaitIdle dev
  Vk.destroyPipeline dev pass.gipFoliagePipe.gbpPipeline Nothing
  Vk.destroyPipelineLayout dev pass.gipFoliagePipe.gbpLayout Nothing
  Vk.destroyPipeline dev pass.gipStandardPipe.gbpPipeline Nothing
  Vk.destroyPipelineLayout dev pass.gipStandardPipe.gbpLayout Nothing
  destroyGBufferTargets ctx pass.gipTargets
  destroyHiZIndirectCuller ctx pass.gipCuller
  destroyGeometryArena ctx pass.gipArena
  destroyGlobalBindlessTable ctx pass.gipBindless
