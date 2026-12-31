{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | `SceneColor` Mip Chain & full `StoneAge Ultra` Compute Post-FX chain recording.
module Ubx.Render.Vk.PostFxRecord
  ( recordCopyHdrOpaque
  , recordBuildSceneColorMips
  , recordPostFxUltraChain
  )
where

import Control.Monad (forM_)
import Data.Bits ((.|.))
import Data.IORef (readIORef, writeIORef)
import Data.Vector qualified as V
import Data.Word (Word32)
import GHC.Float (castFloatToWord32)
import Ubx.Core.Math (Vec2 (..))
import Ubx.Render.UltraOptions
  ( StylizedPostMode (..)
  , ToneMappingMode (..)
  , UltraRenderOptions (..)
  )
import Ubx.Render.Vk.ComputeStage (dispatchComputeGroups, dispatchComputeWords)
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.FullGfxTypes (GpuImageMipChain (..))
import Ubx.Render.Vk.PostFxSetup (PostFxResources (..))
import Ubx.Render.Vk.Resources (GpuBuffer (..), GpuImage (..))
import Ubx.Render.Vk.Transfer (cmdBufferBarrier2, cmdImageBarrier2Ex)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

fw :: Float -> Word32
fw = castFloatToWord32

mipBarrier ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Word32 ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
mipBarrier cmd img lvl =
  cmdImageBarrier2Ex
    cmd
    img
    Vk.IMAGE_ASPECT_COLOR_BIT
    lvl
    1
    0
    1
    Vk.QUEUE_FAMILY_IGNORED
    Vk.QUEUE_FAMILY_IGNORED

recordCopyHdrOpaque :: Vk.CommandBuffer -> PostFxResources -> IO ()
recordCopyHdrOpaque cmd r = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      tr = Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      hi = r.pfrHdrInternal
      w = r.pfrIntW
      h = r.pfrIntH
  -- Copy mip 0 (just written by atmo_ultra_composite in GENERAL) into opaque copy for ocean/waterfall refraction.
  mipBarrier
    cmd
    hi.gimcImage
    0
    Vk.IMAGE_LAYOUT_GENERAL
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    comp
    wr
    tr
    Vk13.ACCESS_2_TRANSFER_READ_BIT
  barrierColor2
    cmd
    r.pfrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk13.ACCESS_2_TRANSFER_WRITE_BIT
    tr
  Vk.cmdCopyImage
    cmd
    hi.gimcImage
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    r.pfrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    ( V.singleton
        ( Vk.ImageCopy
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
            (Vk.Offset3D 0 0 0)
            (Vk.Extent3D w h 1)
        )
    )
  mipBarrier
    cmd
    hi.gimcImage
    0
    Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    tr
    Vk13.ACCESS_2_TRANSFER_READ_BIT
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    (Vk13.ACCESS_2_COLOR_ATTACHMENT_READ_BIT .|. Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT)
  barrierColor2
    cmd
    r.pfrHdrOpaqueCopy.giImage
    Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    rd
    (Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT .|. comp)

recordBuildSceneColorMips :: Vk.CommandBuffer -> PostFxResources -> IO ()
recordBuildSceneColorMips cmd r = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      hi = r.pfrHdrInternal
      w = r.pfrIntW
      h = r.pfrIntH
  mipBarrier
    cmd
    hi.gimcImage
    0
    Vk.IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL
    Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
    Vk13.PIPELINE_STAGE_2_COLOR_ATTACHMENT_OUTPUT_BIT
    Vk13.ACCESS_2_COLOR_ATTACHMENT_WRITE_BIT
    comp
    rd
  -- Build Karis-weighted HDR mip pyramid (mip 0 -> 1 -> 2 -> 3 -> 4).
  forM_ (zip [1 :: Word32 ..] r.pfrDownsampleStages) $ \(dstLvl, st) -> do
    let dw = max 1 (w `div` (2 ^ dstLvl))
        dh = max 1 (h `div` (2 ^ dstLvl))
    mipBarrier cmd hi.gimcImage dstLvl Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL comp wr comp wr
    dispatchComputeWords
      cmd
      st
      [dw, dh, fw (1.0 / fromIntegral dw), fw (1.0 / fromIntegral dh)]
      dw
      dh
    mipBarrier
      cmd
      hi.gimcImage
      dstLvl
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      comp
      wr
      comp
      rd

recordPostFxUltraChain ::
  Vk.CommandBuffer ->
  PostFxResources ->
  Vec2 ->
  Vec2 ->
  UltraRenderOptions ->
  IO ()
recordPostFxUltraChain cmd r sunUv jitterNdc opts = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      dw = r.pfrDispW
      dh = r.pfrDispH
      dwF = fromIntegral dw :: Float
      dhF = fromIntegral dh :: Float
      invW = 1.0 / dwF
      invH = 1.0 / dhF
      toGen img = barrierColor2 cmd img.giImage Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
      toRd img =
        barrierColor2
          cmd
          img.giImage
          Vk.IMAGE_LAYOUT_GENERAL
          Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
          rd
          comp
      bloomOn = opts.uroEnableBloom && opts.uroBloomIntensity > 0.001
      bloomStr = if bloomOn then opts.uroBloomIntensity else 0.0
      effExposure = if opts.uroReduceFlash then min opts.uroExposure 0.52 else opts.uroExposure
      effBloom = if opts.uroReduceFlash then min bloomStr 0.18 else bloomStr
      effGodRays =
        if opts.uroReduceFlash then min opts.uroGodRaysIntensity 0.12 else opts.uroGodRaysIntensity

  -- 1. Auto-Exposure (16x16 shared-memory log-luma reduction)
  dispatchComputeGroups
    cmd
    r.pfrAutoExposureStage
    [ fw dwF
    , fw dhF
    , fw 0.18
    , fw 0.45
    , fw 1.35
    , fw 0.28
    , fw (if opts.uroEnableAutoExposure then 1.0 else 0.0)
    , 0
    ]
    1
    1
    1
  cmdBufferBarrier2 cmd r.pfrExposureSsbo.gbBuffer 0 16 comp wr comp rd

  -- 2. Radial God-Rays
  toGen r.pfrHdrGodRays
  dispatchComputeWords
    cmd
    r.pfrGodRaysStage
    [ fw dwF
    , fw dhF
    , fw sunUv.v2x
    , fw sunUv.v2y
    , fw 0.85
    , fw 0.94
    , fw effGodRays
    , fw (if opts.uroEnableGodRays then 1.0 else 0.0)
    ]
    dw
    dh
  toRd r.pfrHdrGodRays

  -- 3. Physical Bokeh DoF (12-tap Vogel disk, executed at internal resolution intW x intH)
  let iw = r.pfrIntW
      ih = r.pfrIntH
      iwF = fromIntegral iw :: Float
      ihF = fromIntegral ih :: Float
      invIw = 1.0 / iwF
      invIh = 1.0 / ihF
  toGen r.pfrHdrDof
  dispatchComputeWords
    cmd
    r.pfrBokehDofStage
    [ fw iwF
    , fw ihF
    , fw invIw
    , fw invIh
    , fw 0.0
    , fw (opts.uroDofIntensity * 58.0)
    , fw 4.5
    , fw (if opts.uroEnableDepthOfField then 1.0 else 0.0)
    ]
    iw
    ih
  toRd r.pfrHdrDof

  -- 4. TAA (1.0x) / TAAU (0.67x -> 1.0x) ping-pong
  ping <- readIORef r.pfrPingPong
  histOk <- readIORef r.pfrHistoryValid
  let (taauDst, taauSt, rcasSt) =
        if ping
          then (r.pfrHdrTaauB, r.pfrTaauStageB, r.pfrRcasStageB)
          else (r.pfrHdrTaauA, r.pfrTaauStageA, r.pfrRcasStageA)
      histW = if opts.uroEnableTaauRcas then 0.90 else 0.0
      resetF = if histOk && opts.uroEnableTaauRcas then 0.0 else 1.0
  toGen taauDst
  dispatchComputeWords
    cmd
    taauSt
    [ fw dwF
    , fw dhF
    , fw invW
    , fw invH
    , fw jitterNdc.v2x
    , fw jitterNdc.v2y
    , fw histW
    , fw resetF
    ]
    dw
    dh
  toRd taauDst
  writeIORef r.pfrPingPong (not ping)
  writeIORef r.pfrHistoryValid True

  -- 5. HDR-Safe AMD RCAS
  toGen r.pfrHdrRcas
  dispatchComputeWords
    cmd
    rcasSt
    [ fw dwF
    , fw dhF
    , fw 1.0
    , fw (if opts.uroEnableTaauRcas && opts.uroEnableRcas then 1.0 else 0.0)
    ]
    dw
    dh
  toRd r.pfrHdrRcas

  -- 6. Karis + CoD Dual-Filter Tent Bloom (5 mips)
  case r.pfrBloomMips of
    [] -> pure ()
    (m0 : _) -> do
      toGen m0
      dispatchComputeWords
        cmd
        r.pfrBloomPrefilter
        [ fw (fromIntegral m0.giWidth)
        , fw (fromIntegral m0.giHeight)
        , fw (1.0 / fromIntegral m0.giWidth)
        , fw (1.0 / fromIntegral m0.giHeight)
        , fw 0.32
        , fw (effBloom * 1.45)
        , 0
        , 0
        ]
        m0.giWidth
        m0.giHeight
      toRd m0
  forM_ (zip r.pfrBloomDownStages (drop 1 r.pfrBloomMips)) $ \(st, dst) -> do
    toGen dst
    dispatchComputeWords
      cmd
      st
      [ fw (fromIntegral dst.giWidth)
      , fw (fromIntegral dst.giHeight)
      , fw (1.0 / fromIntegral dst.giWidth)
      , fw (1.0 / fromIntegral dst.giHeight)
      , fw 0.32
      , fw effBloom
      , 1
      , 0
      ]
      dst.giWidth
      dst.giHeight
    toRd dst
  forM_ (zip r.pfrBloomUpStages (reverse (take 4 r.pfrBloomMips))) $ \(st, dst) -> do
    barrierColor2
      cmd
      dst.giImage
      Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      (rd .|. wr)
      comp
    dispatchComputeWords
      cmd
      st
      [ fw (fromIntegral dst.giWidth)
      , fw (fromIntegral dst.giHeight)
      , fw (1.0 / fromIntegral dst.giWidth)
      , fw (1.0 / fromIntegral dst.giHeight)
      , fw 0.32
      , fw (effBloom * 0.72)
      , 2
      , 0
      ]
      dst.giWidth
      dst.giHeight
    toRd dst

  -- 7. Velocity Motion Blur (12-tap)
  toGen r.pfrHdrMotionBlur
  dispatchComputeWords
    cmd
    r.pfrMotionBlurStage
    [ fw dwF
    , fw dhF
    , fw invW
    , fw invH
    , fw (opts.uroMotionBlurIntensity * 3.4)
    , fw 0.045
    , fw (if opts.uroEnableMotionBlur then 1.0 else 0.0)
    , 0
    ]
    dw
    dh
  toRd r.pfrHdrMotionBlur

  -- 8. Unified Tonemap & 32^3 Color Grading LUT (AgX Punchy / ACES Filmic)
  let tmOp = case opts.uroToneMapping of
        ToneMapAgX -> 0
        ToneMapAces -> 1
      autoExpF = if opts.uroEnableAutoExposure then 1 else 0
  toGen r.pfrLdrTonemapped
  dispatchComputeWords
    cmd
    r.pfrTonemapStage
    [ fw dwF
    , fw dhF
    , fw invW
    , fw invH
    , fw effExposure
    , fw (if bloomOn then effBloom else 0.0)
    , fw (if opts.uroEnableGodRays then effGodRays * 0.45 else 0.0)
    , fw opts.uroLutStrength
    , fw 0.22
    , tmOp
    , autoExpF
    , 0
    ]
    dw
    dh

  -- 9. Optional Stylized Mode (Clean 3D copy / Outline / 16-Bit Retro / Tokusatsu Film)
  toGen r.pfrLdrFinal
  case opts.uroStylizedMode of
    PostClean3D -> do
      barrierColor2
        cmd
        r.pfrLdrTonemapped.giImage
        Vk.IMAGE_LAYOUT_GENERAL
        Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
        Vk13.ACCESS_2_TRANSFER_READ_BIT
        Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      barrierColor2
        cmd
        r.pfrLdrFinal.giImage
        Vk.IMAGE_LAYOUT_GENERAL
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        Vk13.ACCESS_2_TRANSFER_WRITE_BIT
        Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
      Vk.cmdCopyImage
        cmd
        r.pfrLdrTonemapped.giImage
        Vk.IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL
        r.pfrLdrFinal.giImage
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        ( V.singleton
            ( Vk.ImageCopy
                (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                (Vk.Offset3D 0 0 0)
                (Vk.ImageSubresourceLayers Vk.IMAGE_ASPECT_COLOR_BIT 0 0 1)
                (Vk.Offset3D 0 0 0)
                (Vk.Extent3D dw dh 1)
            )
        )
      barrierColor2
        cmd
        r.pfrLdrFinal.giImage
        Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
        Vk.IMAGE_LAYOUT_GENERAL
        (rd .|. wr)
        comp
    PostStylizedOutline -> do
      toRd r.pfrLdrTonemapped
      dispatchComputeWords
        cmd
        r.pfrOutlineStage
        [fw dwF, fw dhF, fw invW, fw invH, fw 0.04, fw 0.38, fw 0.85, fw 1.0]
        dw
        dh
    PostRetro16Bit -> do
      toRd r.pfrLdrTonemapped
      dispatchComputeWords
        cmd
        r.pfrRetroStage
        [fw dwF, fw dhF, fw 3.0, fw 0.35, fw 1.0, 0, 0, 0]
        dw
        dh
    PostTokusatsuFilm -> do
      mipBarrier
        cmd
        r.pfrLdrTonemapped.giImage
        0
        Vk.IMAGE_LAYOUT_GENERAL
        Vk.IMAGE_LAYOUT_GENERAL
        comp
        wr
        comp
        rd
      let filmExp = if opts.uroReduceFlash then 0.84 else 1.02
      dispatchComputeWords
        cmd
        r.pfrFilmStage
        [ dw
        , dh
        , fw filmExp
        , fw 1.0
        , 6 -- fog + dof warm film tint
        , 1
        , fw 0.12
        , fw 0.18
        , fw 0.16
        , fw 0.96
        , fw 0.80
        , fw 0.62
        ]
        dw
        dh
  let _ = zero :: Vk.Offset3D
  pure ()
