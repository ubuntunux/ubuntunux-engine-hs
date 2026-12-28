{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Command-buffer recording helpers for `EnvironmentScenePass` (`Phase 7-D`).
module Ubx.Render.Vk.EnvSceneRecord
  ( recordOpaqueCraterPass
  , recordComputeEnv
  , recordTranslucentPass
  )
where

import Data.Bits ((.|.))
import Data.Vector qualified as V
import Data.Word (Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr)
import GHC.Float (castFloatToWord32)
import Ubx.Core.Math (Vec2 (..), Vec3 (..))
import Ubx.Render.Passes.Environment
  ( AtmosphereParams (..)
  , FroxelFogConfig (..)
  , OceanWaterConfig (..)
  )
import Ubx.Render.Vk.Arena (GeometryArena (..), MeshArenaSlice (..))
import Ubx.Render.Vk.Bindless (GBufferPushConstants (..))
import Ubx.Render.Vk.ComputeStage (dispatchComputeGroups, dispatchComputeWords)
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.EnvSceneSetup (EnvGpuResources (..), TranslucentDrawRef (..))
import Ubx.Render.Vk.GBufferTargets (GBufferPipeline (..), GBufferTargets (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.Transfer (cmdImageBarrier2Ex)
import Ubx.Render.Vk.TranslucentPipe (ForwardTranslucentPipe (..))
import Ubx.Render.Vk.VolumeImage (GpuImage3D (..))
import Vulkan.CStruct.Extends (SomeStruct (..))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

divCeil :: Word32 -> Word32 -> Word32
divCeil a b = (a + b - 1) `div` b

fw :: Float -> Word32
fw = castFloatToWord32

zeroPc :: GBufferPushConstants
zeroPc = GBufferPushConstants 0 0 0.0 0.0

recordOpaqueCraterPass ::
  Vk.CommandBuffer ->
  GBufferTargets ->
  GBufferPipeline ->
  Vk.DescriptorSet ->
  GeometryArena ->
  [TranslucentDrawRef] ->
  IO ()
recordOpaqueCraterPass cmd t gbufPipe bindlessSet arena opaqueDraws = do
  let w = t.gbtWidth
      h = t.gbtHeight
      clrImg img =
        barrierColor2
          cmd
          img
          Vk.IMAGE_LAYOUT_UNDEFINED
          Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
          Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
          Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
  mapM_
    clrImg
    [ t.gbtRt0Albedo.giImage
    , t.gbtRt1Material.giImage
    , t.gbtRt2Normal.giImage
    , t.gbtRt3Velocity.giImage
    ]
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
  let mkAtt v r g b a =
        SomeStruct
          ( zero
              { Vk13.imageView = v
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.Color (Vk.Float32 r g b a)
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      cAtts =
        V.fromList
          [ mkAtt t.gbtRt0Albedo.giView 0.0 0.0 0.0 0.0
          , mkAtt t.gbtRt1Material.giView 0.7 0.0 0.5 0.5
          , mkAtt t.gbtRt2Normal.giView 0.5 1.0 0.5 0.0
          , mkAtt t.gbtRt3Velocity.giView 0.0 0.0 0.0 0.0
          ]
      dAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = t.gbtDepth.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_CLEAR
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              , Vk13.clearValue = Vk.DepthStencil (Vk.ClearDepthStencilValue 0.0 0)
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      ext = Vk.Extent2D w h
      rInfo =
        zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = cAtts
          , Vk13.depthAttachment = Just dAtt
          }
  Vk13.cmdBeginRendering cmd rInfo
  Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral h) 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS gbufPipe.gbpPipeline
  Vk.cmdBindDescriptorSets
    cmd
    Vk.PIPELINE_BIND_POINT_GRAPHICS
    gbufPipe.gbpLayout
    0
    (V.singleton bindlessSet)
    V.empty
  with zeroPc $ \ptr ->
    Vk.cmdPushConstants
      cmd
      gbufPipe.gbpLayout
      (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
      0
      16
      (castPtr ptr)
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton arena.gaVertexBuffer.gbBuffer) (V.singleton 0)
  Vk.cmdBindIndexBuffer cmd arena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
  mapM_
    ( \dr ->
        Vk.cmdDrawIndexed
          cmd
          dr.tdrSlice.masIndexCount
          1
          dr.tdrSlice.masFirstIndex
          dr.tdrSlice.masVertexOffset
          dr.tdrInstanceIndex
    )
    opaqueDraws
  Vk13.cmdEndRendering cmd

recordComputeEnv ::
  Vk.CommandBuffer ->
  GBufferTargets ->
  EnvGpuResources ->
  AtmosphereParams ->
  FroxelFogConfig ->
  OceanWaterConfig ->
  Float ->
  IO ()
recordComputeEnv cmd t e atmo fog ocean timeSec = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      w = t.gbtWidth
      h = t.gbtHeight
      Vec3 rx ry rz = atmo.apRayleighScale
      Vec3 mx my mz = atmo.apMieScale
      Vec3 sx sy sz = atmo.apSunDir
      Vec3 mnx mny mnz = atmo.apMoonDir
      Vec3 fcR fcG fcB = fog.ffcSunColor
      Vec2 wdX wdY = ocean.owcWindDir

  -- 1. Bruneton Transmittance LUT (256x64)
  barrierColor2
    cmd
    e.egrTransmittanceLut.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    wr
    comp
  let tPc =
        [ fw rx
        , fw ry
        , fw rz
        , fw atmo.apRayleighHeightKm
        , fw mx
        , fw my
        , fw mz
        , fw atmo.apMieHeightKm
        , fw atmo.apOzoneScale
        , fw atmo.apPlanetRadiusKm
        , fw atmo.apAtmosphereRadiusKm
        , fw atmo.apSunIntensity
        ]
  dispatchComputeWords cmd e.egrTransStage tPc 256 64
  barrierColor2
    cmd
    e.egrTransmittanceLut.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- 2. Bruneton Irradiance LUT (64x16)
  barrierColor2
    cmd
    e.egrIrradianceLut.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    wr
    comp
  let iPc = [fw rx, fw ry, fw rz, fw atmo.apSunIntensity, fw mx, fw my, fw mz, fw atmo.apGroundAlbedo]
  dispatchComputeWords cmd e.egrIrrStage iPc 64 16
  barrierColor2
    cmd
    e.egrIrradianceLut.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- 3. Bruneton 3D Scattering LUT (32x32x32, local_size 4x4x4)
  barrierColor2
    cmd
    e.egrScatteringLut.gi3Image
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    wr
    comp
  let sPc =
        [ fw rx
        , fw ry
        , fw rz
        , fw atmo.apRayleighHeightKm
        , fw mx
        , fw my
        , fw mz
        , fw atmo.apMieHeightKm
        , fw atmo.apOzoneScale
        , fw atmo.apPlanetRadiusKm
        , fw atmo.apAtmosphereRadiusKm
        , fw atmo.apMieG
        ]
  dispatchComputeGroups cmd e.egrScatStage sPc 8 8 8
  barrierColor2
    cmd
    e.egrScatteringLut.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- 4. 3D Froxel Fog Inject (80x45x32, local_size 4x4x4)
  barrierColor2 cmd e.egrFroxelRaw.gi3Image Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  let injPc =
        [ fw sx
        , fw sy
        , fw sz
        , fw fog.ffcDensity
        , fw fcR
        , fw fcG
        , fw fcB
        , fw fog.ffcAnisotropyG
        , fw mnx
        , fw mny
        , fw mnz
        , fw 0.9
        , 1
        , fw timeSec
        , fw fog.ffcHeightFalloff
        , fw fog.ffcFarM
        ]
  dispatchComputeGroups cmd e.egrFroxInjStage injPc (divCeil 80 4) (divCeil 45 4) (divCeil 32 4)
  barrierColor2
    cmd
    e.egrFroxelRaw.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- 5. 3D Froxel Fog Integrate (80x45, local_size 8x8x1)
  barrierColor2
    cmd
    e.egrFroxelIntegrated.gi3Image
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_GENERAL
    wr
    comp
  dispatchComputeWords
    cmd
    e.egrFroxIntStage
    [fw fog.ffcFarM, fw fog.ffcExtinctionScale, fw 0.0, fw 0.0]
    80
    45
  barrierColor2
    cmd
    e.egrFroxelIntegrated.gi3Image
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp

  -- 6. Shared-Memory FFT Ocean Spectrum (128x128, local_size 16x16x1 -> 8x8x1)
  barrierColor2 cmd e.egrOceanDisp.giImage Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  let oPc =
        [ ocean.owcGridSize
        , fw timeSec
        , fw ocean.owcWindSpeed
        , fw ocean.owcRainIntensity
        , fw wdX
        , fw wdY
        , fw ocean.owcPatchSizeM
        , fw ocean.owcChoppiness
        ]
  dispatchComputeGroups
    cmd
    e.egrOceanStage
    oPc
    (divCeil ocean.owcGridSize 16)
    (divCeil ocean.owcGridSize 16)
    1
  barrierColor2
    cmd
    e.egrOceanDisp.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    Vk13.PIPELINE_STAGE_2_ALL_GRAPHICS_BIT

  -- 7. Sky Dome + Aerial Perspective + Froxel Fog Composite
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
    Vk.IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_LATE_FRAGMENT_TESTS_BIT
    Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
    comp
    rd
  barrierColor2
    cmd
    t.gbtRt0Albedo.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2
    cmd
    t.gbtRt2Normal.giImage
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    comp
  barrierColor2 cmd e.egrHdrMain.giImage Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
  dispatchComputeWords cmd e.egrSkyCompStage [] w h

recordTranslucentPass ::
  Vk.CommandBuffer ->
  GBufferTargets ->
  EnvGpuResources ->
  Vk.DescriptorSet ->
  GeometryArena ->
  [TranslucentDrawRef] ->
  [TranslucentDrawRef] ->
  IO ()
recordTranslucentPass cmd t e bindlessSet arena waterDraws fxDraws = do
  let w = t.gbtWidth
      h = t.gbtHeight
      ext = Vk.Extent2D w h
      sub = Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1
  barrierColor2
    cmd
    e.egrHdrMain.giImage
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_READ_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
  barrierColor2
    cmd
    e.egrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_UNDEFINED
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
  Vk.cmdCopyImage
    cmd
    e.egrHdrMain.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    e.egrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    ( V.singleton $
        Vk.ImageCopy
          { Vk.srcSubresource = sub
          , Vk.srcOffset = Vk.Offset3D 0 0 0
          , Vk.dstSubresource = sub
          , Vk.dstOffset = Vk.Offset3D 0 0 0
          , Vk.extent = Vk.Extent3D w h 1
          }
    )
  barrierColor2
    cmd
    e.egrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.ACCESS_2_SHADER_READ_BIT
    Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT
  barrierColor2
    cmd
    e.egrHdrMain.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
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
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
    Vk13.ACCESS_2_SHADER_READ_BIT
    (Vk13.PIPELINE_STAGE_2_EARLY_FRAGMENT_TESTS_BIT .|. Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT)
    (Vk13.ACCESS_2_DEPTH_STENCIL_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_SHADER_READ_BIT)
  let cAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = e.egrHdrMain.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      dAtt =
        SomeStruct
          ( zero
              { Vk13.imageView = t.gbtDepth.giView
              , Vk13.imageLayout = Vk.IMAGE_LAYOUT_DEPTH_READ_ONLY_OPTIMAL
              , Vk13.loadOp = Vk.ATTACHMENT_LOAD_OP_LOAD
              , Vk13.storeOp = Vk.ATTACHMENT_STORE_OP_STORE
              } ::
              Vk13.RenderingAttachmentInfo '[]
          )
      rInfo =
        zero
          { Vk13.renderArea = Vk.Rect2D (Vk.Offset2D 0 0) ext
          , Vk13.layerCount = 1
          , Vk13.colorAttachments = V.singleton cAtt
          , Vk13.depthAttachment = Just dAtt
          }
      drawBucket pipe sets bucket = do
        Vk.cmdBindPipeline cmd Vk.PIPELINE_BIND_POINT_GRAPHICS pipe.ftpPipeline
        Vk.cmdBindDescriptorSets
          cmd
          Vk.PIPELINE_BIND_POINT_GRAPHICS
          pipe.ftpPipeLayout
          0
          (V.fromList sets)
          V.empty
        with zeroPc $ \ptr ->
          Vk.cmdPushConstants
            cmd
            pipe.ftpPipeLayout
            (Vk.SHADER_STAGE_VERTEX_BIT .|. Vk.SHADER_STAGE_FRAGMENT_BIT)
            0
            16
            (castPtr ptr)
        mapM_
          ( \dr ->
              Vk.cmdDrawIndexed
                cmd
                dr.tdrSlice.masIndexCount
                1
                dr.tdrSlice.masFirstIndex
                dr.tdrSlice.masVertexOffset
                dr.tdrInstanceIndex
          )
          bucket
  Vk13.cmdBeginRendering cmd rInfo
  Vk.cmdSetViewport cmd 0 (V.singleton (Vk.Viewport 0 0 (fromIntegral w) (fromIntegral h) 0 1))
  Vk.cmdSetScissor cmd 0 (V.singleton (Vk.Rect2D (Vk.Offset2D 0 0) ext))
  Vk.cmdBindVertexBuffers cmd 0 (V.singleton arena.gaVertexBuffer.gbBuffer) (V.singleton 0)
  Vk.cmdBindIndexBuffer cmd arena.gaIndexBuffer.gbBuffer 0 Vk.INDEX_TYPE_UINT32
  drawBucket e.egrWaterPipe [bindlessSet, e.egrWaterSet1] waterDraws
  drawBucket e.egrFxPipe [bindlessSet] fxDraws
  Vk13.cmdEndRendering cmd
