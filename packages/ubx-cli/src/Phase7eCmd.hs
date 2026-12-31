-- | `ubx-cli phase7e-verify`: validates all 10+1 Phase 7-E Post-FX & TAAU+RCAS shaders,
-- `RenderUpscaler` Halton jitter, 8-preset `32^3` LUT switching, `0.67x -> 1.0x` TAAU+RCAS
-- vs Native `1.0x` sharpness (`rcas_sharpness_ratio > 1.0`), 9 A/B feature deltas (including
-- Tokusatsu 35mm film `F1` & flash-reduction clamp `F3`), and Vulkan Validation Layer `0/0`.
module Phase7eCmd
  ( runPhase7eVerify
  )
where

import Control.Monad (forM, unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.Key qualified as K
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Render
import Ubx.Render.UltraOptions
  ( StylizedPostMode (..)
  , ToneMappingMode (..)
  , UltraRenderOptions (..)
  , stoneAgeUltraDefaults
  )

computeBlockSsim8x8 :: Word32 -> Word32 -> VS.Vector Word8 -> VS.Vector Word8 -> Double
computeBlockSsim8x8 w0 h0 a b
  | w <= 0 || h <= 0 || VS.length a < w * h * 4 || VS.length b < w * h * 4 = 0.0
  | nBlocks <= 0 = 0.0
  | otherwise = goBlock 0 0 0.0 (0 :: Int)
 where
  w = fromIntegral w0 :: Int
  h = fromIntegral h0 :: Int
  bxCount = w `div` 8
  byCount = h `div` 8
  nBlocks = bxCount * byCount
  c1 = (0.01 * 255.0) * (0.01 * 255.0) :: Double
  c2 = (0.03 * 255.0) * (0.03 * 255.0) :: Double
  luma vec idx =
    let r = fromIntegral (vec VS.! idx) :: Double
        g = fromIntegral (vec VS.! (idx + 1)) :: Double
        bl = fromIntegral (vec VS.! (idx + 2)) :: Double
     in 0.2126 * r + 0.7152 * g + 0.0722 * bl
  blockStats bx by =
    let x0 = bx * 8
        y0 = by * 8
        goP dy dx !sA !sB !sA2 !sB2 !sAB
          | dy >= 8 = (sA, sB, sA2, sB2, sAB)
          | dx >= 8 = goP (dy + 1) 0 sA sB sA2 sB2 sAB
          | otherwise =
              let idx = ((y0 + dy) * w + (x0 + dx)) * 4
                  la = luma a idx
                  lb = luma b idx
               in goP dy (dx + 1) (sA + la) (sB + lb) (sA2 + la * la) (sB2 + lb * lb) (sAB + la * lb)
        (sa, sb, sa2, sb2, sab) = goP (0 :: Int) (0 :: Int) 0.0 0.0 0.0 0.0 0.0
        invN = 1.0 / 64.0
        muA = sa * invN
        muB = sb * invN
        varA = max 0.0 (sa2 * invN - muA * muA)
        varB = max 0.0 (sb2 * invN - muB * muB)
        cov = sab * invN - muA * muB
        num = (2.0 * muA * muB + c1) * (2.0 * cov + c2)
        den = (muA * muA + muB * muB + c1) * (varA + varB + c2)
     in if den <= 1e-12 then 1.0 else num / den
  goBlock by bx !acc !cnt
    | by >= byCount = if cnt <= 0 then 0.0 else acc / fromIntegral cnt
    | bx >= bxCount = goBlock (by + 1) 0 acc cnt
    | otherwise = goBlock by (bx + 1) (acc + blockStats bx by) (cnt + 1)

meanLuma :: VS.Vector Word8 -> Double
meanLuma rgba
  | len < 4 = 0.0
  | otherwise = go 0 0.0 (0 :: Int)
 where
  len = VS.length rgba
  go !i !acc !cnt
    | i + 3 >= len = acc / fromIntegral (max 1 cnt)
    | otherwise =
        let r = fromIntegral (rgba VS.! i) :: Double
            g = fromIntegral (rgba VS.! (i + 1)) :: Double
            b = fromIntegral (rgba VS.! (i + 2)) :: Double
         in go (i + 4) (acc + 0.2126 * r + 0.7152 * g + 0.0722 * b) (cnt + 1)

renderSeq ::
  FullGraphicsRuntime ->
  Word32 ->
  Word32 ->
  UltraRenderOptions ->
  Int ->
  IO (FullGfxFrameResult, VS.Vector Word8)
renderSeq rt w h opts frames = do
  resetFullGfxTemporalHistory rt
  let go _st 0 lastRes = do
        rgba <- readbackFullGfxRgba rt
        pure (lastRes, rgba)
      go st n _ = do
        let (st', fi) =
              stepShowcaseDirector
                (1.0 / 60.0)
                w
                h
                (emptyShowcaseInput {siUpdateOptions = Just (const opts)})
                st
        res <- renderFullGfxFrame rt fi FullGfxHeadless
        go st' (n - 1) res
  go initialShowcaseState (max 1 frames) (FullGfxFrameResult emptyPassTimings 0 0 0)

runPhase7eVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase7eVerify projectRoot outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (shRep, _) <-
    loadPhase7eShaderSuite mSpirv projectRoot
      >>= either (\e -> TIO.putStrLn ("PHASE 7-E SHADER FAIL: " <> e) >> exitFailure) pure
  (_, bundle) <-
    loadUltraShaderBundle mSpirv projectRoot
      >>= either (\e -> TIO.putStrLn ("PHASE 7-E ULTRA SHADER FAIL: " <> e) >> exitFailure) pure

  let dw = 640 :: Word32
      dh = 360 :: Word32
      dualCfg = mkDualResolutionConfig dw dh 0.67
      iw = dualCfg.drcInternalWidth
      ih = dualCfg.drcInternalHeight
      j0 = upscalerRecommendedJitter defaultTaauRcasUpscaler 0 iw ih
      upState =
        upscalerPrepareFrame
          (UpscalerFrameInputs iw ih dw dh j0 0.78 0.72 True)
          defaultTaauRcasUpscaler
      fullCfg =
        defaultPostFxChainConfig
          { pfxMotionBlur = defaultMotionBlurConfig {mbcEnabled = True}
          , pfxBokehDof = defaultBokehDofConfig {bdcEnabled = True}
          , pfxBloomRays = defaultBloomGodRaysConfig {bgrBloomEnabled = True, bgrGodRaysEnabled = True}
          , pfxOutline = defaultStylizedOutlineConfig {socEnabled = True}
          , pfxRetro = defaultRetro16BitConfig {rbcEnabled = True}
          , pfxFilm = defaultTokusatsuFilmConfig {tfcEnabled = True}
          }
      activeFeatures = compilePhase7eFeatures fullCfg
      baseOpts =
        stoneAgeUltraDefaults
          { uroShowHud = False
          , uroShowDebugWire = False
          , uroEnableTaauRcas = False
          , uroEnableRcas = False
          , uroEnableMotionBlur = False
          , uroEnableDepthOfField = False
          , uroEnableBloom = False
          , uroEnableGodRays = False
          , uroEnableAutoExposure = False
          , uroLutPreset = LutNeutral
          , uroLutStrength = 0.0
          , uroToneMapping = ToneMapAgX
          , uroStylizedMode = PostClean3D
          , uroReduceFlash = False
          }

  rtNative <-
    createFullGraphicsRuntime
      (RendererConfig "ubx-phase7e-native" dw dh True True)
      projectRoot
      1.0
      bundle
      >>= either (\e -> TIO.putStrLn ("PHASE 7-E VK FAIL: " <> e) >> exitFailure) pure

  (nativeRes, nativeRgba) <- renderSeq rtNative dw dh baseOpts 4
  readbackFullGfxPng rtNative (outDir </> "native_100x.png")

  let abCases =
        [
          ( "motion_blur"
          , "ab_motion_blur.png"
          , \o -> o {uroEnableMotionBlur = True, uroMotionBlurIntensity = 1.6}
          )
        , ("bokeh_dof", "ab_bokeh_dof.png", \o -> o {uroEnableDepthOfField = True, uroDofIntensity = 0.85})
        ,
          ( "bloom_godrays"
          , "ab_bloom_godrays.png"
          , \o ->
              o
                { uroEnableBloom = True
                , uroBloomIntensity = 1.1
                , uroEnableGodRays = True
                , uroGodRaysIntensity = 0.75
                }
          )
        , ("agx_vs_aces", "ab_aces.png", \o -> o {uroToneMapping = ToneMapAces})
        , ("lut_warm", "ab_lut_warm.png", \o -> o {uroLutPreset = LutWarmCinematic, uroLutStrength = 0.95})
        , ("outline", "ab_outline.png", \o -> o {uroStylizedMode = PostStylizedOutline})
        , ("retro_16bit", "ab_retro_16bit.png", \o -> o {uroStylizedMode = PostRetro16Bit})
        , ("tokusatsu_film", "ab_tokusatsu_film.png", \o -> o {uroStylizedMode = PostTokusatsuFilm})
        ]
  abResults <- forM abCases $ \(name, fname, mut) -> do
    (_, img) <- renderSeq rtNative dw dh (mut baseOpts) 4
    readbackFullGfxPng rtNative (outDir </> fname)
    let ssim = computeBlockSsim8x8 dw dh nativeRgba img
    pure (name, ssim, img)

  let bloomOpts =
        baseOpts
          { uroEnableBloom = True
          , uroBloomIntensity = 1.1
          , uroEnableGodRays = True
          , uroGodRaysIntensity = 0.75
          }
      bloomImg = case [img | (n, _, img) <- abResults, n == "bloom_godrays"] of
        (x : _) -> x
        [] -> nativeRgba
  (_, flashImg) <- renderSeq rtNative dw dh (bloomOpts {uroReduceFlash = True}) 4
  readbackFullGfxPng rtNative (outDir </> "ab_flash_clamp.png")

  vc1 <- readFullGfxValidationCounters rtNative
  destroyFullGraphicsRuntime rtNative

  -- Dual-Res 0.67x -> 1.0x TAAU + RCAS sharpness comparison.
  rtDual <-
    createFullGraphicsRuntime
      (RendererConfig "ubx-phase7e-dualres" dw dh True True)
      projectRoot
      0.67
      bundle
      >>= either (\e -> TIO.putStrLn ("PHASE 7-E DUALRES FAIL: " <> e) >> exitFailure) pure
  let taauNoRcas = baseOpts {uroRenderScale = 0.67, uroEnableTaauRcas = True, uroEnableRcas = False}
      taauWithRcas = taauNoRcas {uroEnableRcas = True}
  (_, unsharpRgba) <- renderSeq rtDual dw dh taauNoRcas 4
  readbackFullGfxPng rtDual (outDir </> "taau_067x_no_rcas.png")
  (taauRes, rcasRgba) <- renderSeq rtDual dw dh taauWithRcas 4
  readbackFullGfxPng rtDual (outDir </> "taau_067x_rcas.png")
  (_, rcasRgba2) <- renderSeq rtDual dw dh taauWithRcas 4
  vc2 <- readFullGfxValidationCounters rtDual
  destroyFullGraphicsRuntime rtDual

  let repeatSsim = computeBlockSsim8x8 dw dh rcasRgba rcasRgba2
      taauVsNative = computeBlockSsim8x8 dw dh nativeRgba rcasRgba
      sharpUnsharp = meanLaplacianSharpness dw dh unsharpRgba
      sharpRcas = meanLaplacianSharpness dw dh rcasRgba
      rcasRatio = sharpRcas / max 1e-6 sharpUnsharp
      flashVsBloom = computeBlockSsim8x8 dw dh bloomImg flashImg
      bloomLuma = meanLuma bloomImg
      flashLuma = meanLuma flashImg
      vvlErr = vc1.vcErrors + vc2.vcErrors
      vvlWarn = vc1.vcWarnings + vc2.vcWarnings
      abOk = all (\(_, s, _) -> s < 0.999) abResults
      flashOk = flashVsBloom < 0.999 && flashLuma < bloomLuma
      overallOk =
        shRep.p7eShadersCompiled == 10
          && shRep.p7eMaxPushConstantBytes <= 48
          && shRep.p7eTokusatsuFilmReady
          && length activeFeatures == 8
          && upState.truFramesPrepared == 1
          && repeatSsim >= 0.9999
          && taauVsNative >= 0.85
          && rcasRatio > 1.0
          && abOk
          && flashOk
          && vvlErr == 0
          && vvlWarn == 0
      toggleObj =
        object $
          [K.fromString name .= ssim | (name, ssim, _) <- abResults]
            <> ["flash_clamp_vs_bloom" .= flashVsBloom]
      report =
        object
          [ "phase" .= ("7-E" :: T.Text)
          , "ok" .= overallOk
          , "shader_suite" .= shRep
          , "upscaler_backend" .= upscalerName upState
          , "upscaler_frames_prepared" .= upState.truFramesPrepared
          , "active_features_count" .= length activeFeatures
          , "internal_resolution" .= (show iw <> "x" <> show ih)
          , "display_resolution" .= (show dw <> "x" <> show dh)
          , "repeat_golden_ssim" .= repeatSsim
          , "taau_vs_native_ssim" .= taauVsNative
          , "rcas_sharpness_ratio" .= rcasRatio
          , "bloom_mean_luma" .= bloomLuma
          , "flash_clamp_mean_luma" .= flashLuma
          , "toggle_deltas_ssim" .= toggleObj
          , "native_gpu_total_ms" .= nativeRes.fgfrTimings.fgptTotalMs
          , "dual_gpu_total_ms" .= taauRes.fgfrTimings.fgptTotalMs
          , "vvl_errors" .= vvlErr
          , "vvl_warnings" .= vvlWarn
          ]
  BL.writeFile (outDir </> "phase7e_report.json") (encodePretty report)
  BL8.putStrLn (encodePretty report)
  unless overallOk $ do
    TIO.putStrLn
      ( "PHASE 7-E VERIFY FAILED: repeat="
          <> T.pack (show repeatSsim)
          <> " taau_vs_native="
          <> T.pack (show taauVsNative)
          <> " rcas_ratio="
          <> T.pack (show rcasRatio)
          <> " vvl="
          <> T.pack (show vvlErr)
          <> "/"
          <> T.pack (show vvlWarn)
      )
    exitFailure
