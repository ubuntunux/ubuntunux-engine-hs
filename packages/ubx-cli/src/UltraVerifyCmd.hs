-- | `ubx-cli ultra-verify`: verifies all 14 `StoneAge Ultra` toggles produce real pixel
-- deltas (8x8 luminance `MSSIM < 0.999`), Hi-Z occlusion culling (`culled > 0`),
-- Dual-Res `0.67x->1.0x`, `AgX vs ACES`, `PostTokusatsuFilm`, live AOV PNGs, and Vulkan
-- Validation Layer `0/0`.
module UltraVerifyCmd
  ( runUltraVerify
  )
where

import Control.Monad (forM, forM_, unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Render
import Ubx.Render.UltraOptions
  ( DebugAovTarget (..)
  , PointLightShadowMode (..)
  , StylizedPostMode (..)
  , ToneMappingMode (..)
  , UltraRenderOptions (..)
  , stoneAgeUltraDefaults
  )

-- | Non-overlapping 8x8 block-averaged luminance MSSIM (Wang et al. 2004).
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

-- | Mean absolute RGB channel difference and maximum single-channel delta (0..255).
computeMadMax :: VS.Vector Word8 -> VS.Vector Word8 -> (Double, Int)
computeMadMax a b
  | len < 4 = (0.0, 0)
  | otherwise = go 0 0.0 0
 where
  len = min (VS.length a) (VS.length b)
  nPixels = len `div` 4
  go !i !sumD !maxD
    | i + 3 >= len = (sumD / fromIntegral (max 1 nPixels * 3), maxD)
    | otherwise =
        let dr = abs (fromIntegral (a VS.! i) - fromIntegral (b VS.! i) :: Int)
            dg = abs (fromIntegral (a VS.! (i + 1)) - fromIntegral (b VS.! (i + 1)) :: Int)
            db = abs (fromIntegral (a VS.! (i + 2)) - fromIntegral (b VS.! (i + 2)) :: Int)
            m = max maxD (max dr (max dg db))
         in go (i + 4) (sumD + fromIntegral (dr + dg + db)) m

renderSequence ::
  FullGraphicsRuntime ->
  Word32 ->
  Word32 ->
  UltraRenderOptions ->
  Int ->
  IO (FullGfxFrameResult, VS.Vector Word8)
renderSequence rt w h opts frames = do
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

toggleSpecs :: [(String, UltraRenderOptions -> UltraRenderOptions)]
toggleSpecs =
  [ ("pcss", \o -> o {uroEnablePcss = False})
  , ("dpsm", \o -> o {uroPointShadowMode = PointShadowNone})
  , ("gtao", \o -> o {uroEnableGtao = False})
  , ("ssr", \o -> o {uroEnableSsr = False})
  , ("ssgi", \o -> o {uroEnableSsgi = False})
  , ("froxel_fog", \o -> o {uroEnableVolumetricFog = False})
  , ("ifft_ocean", \o -> o {uroEnableOceanIfft = False})
  , ("caustics", \o -> o {uroEnableOceanCaustics = False})
  , ("clouds", \o -> o {uroEnableClouds = False})
  , ("dof", \o -> o {uroEnableDepthOfField = False})
  , ("bloom", \o -> o {uroEnableBloom = False})
  , ("god_rays", \o -> o {uroEnableGodRays = False})
  , ("motion_blur", \o -> o {uroEnableMotionBlur = False})
  , ("taau_rcas", \o -> o {uroEnableTaauRcas = False})
  ]

extraSpecs :: [(String, UltraRenderOptions -> UltraRenderOptions)]
extraSpecs =
  [ ("aces_vs_agx", \o -> o {uroToneMapping = ToneMapAces})
  , ("tokusatsu_film", \o -> o {uroStylizedMode = PostTokusatsuFilm})
  ]

aovSpecs :: [(String, DebugAovTarget)]
aovSpecs =
  [ ("aov_csm", AovCsmAtlas)
  , ("aov_dpsm", AovDpsmAtlas)
  , ("aov_gbuffer_normal", AovGBufferNormal)
  , ("aov_ocean_ifft", AovOceanIfft)
  ]

runUltraVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runUltraVerify projectRoot outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (shRep, bundle) <-
    loadUltraShaderBundle mSpirv projectRoot
      >>= either (\e -> TIO.putStrLn ("ULTRA SHADER FAIL: " <> e) >> exitFailure) pure
  let w = 960 :: Word32
      h = 540 :: Word32
      baseOpts = stoneAgeUltraDefaults {uroShowHud = False, uroShowDebugWire = False}
      hudOpts = stoneAgeUltraDefaults {uroShowHud = True, uroShowDebugWire = True}
  rt <-
    createFullGraphicsRuntime (RendererConfig "ubx-ultra-verify" w h True True) projectRoot 1.0 bundle
      >>= either (\e -> TIO.putStrLn ("ULTRA VK FAIL: " <> e) >> exitFailure) pure
  (baseRes, baseRgba) <- renderSequence rt w h baseOpts 4
  readbackFullGfxPng rt (outDir </> "ultra_all_on.png")
  (_, baseRgba2) <- renderSequence rt w h baseOpts 4
  let detSsim = computeBlockSsim8x8 w h baseRgba baseRgba2
      detOk = detSsim >= 0.99999
  _ <- renderSequence rt w h hudOpts 4
  readbackFullGfxPng rt (outDir </> "ultra_showcase_hud.png")

  toggleResults <- forM toggleSpecs $ \(name, mut) -> do
    (_, offRgba) <- renderSequence rt w h (mut baseOpts) 4
    readbackFullGfxPng rt (outDir </> ("ab_" <> name <> "_off.png"))
    let ssim = computeBlockSsim8x8 w h baseRgba offRgba
        (mad, maxD) = computeMadMax baseRgba offRgba
        ok = ssim < 0.999
    pure (name, ssim, mad, maxD, ok)

  extraResults <- forM extraSpecs $ \(name, mut) -> do
    (_, altRgba) <- renderSequence rt w h (mut baseOpts) 4
    readbackFullGfxPng rt (outDir </> ("ab_" <> name <> ".png"))
    let ssim = computeBlockSsim8x8 w h baseRgba altRgba
        (mad, maxD) = computeMadMax baseRgba altRgba
    pure (name, ssim, mad, maxD, ssim < 0.999)

  forM_ aovSpecs $ \(name, tgt) -> do
    _ <- renderSequence rt w h (baseOpts {uroDebugAov = tgt}) 2
    readbackFullGfxPng rt (outDir </> (name <> ".png"))

  vc1 <- readFullGfxValidationCounters rt
  destroyFullGraphicsRuntime rt

  -- Separate Dual-Res 0.67x -> 1.0x runtime check.
  rtDual <-
    createFullGraphicsRuntime (RendererConfig "ubx-ultra-dualres" w h True True) projectRoot 0.67 bundle
      >>= either (\e -> TIO.putStrLn ("ULTRA DUALRES FAIL: " <> e) >> exitFailure) pure
  (dualRes, _) <- renderSequence rtDual w h (baseOpts {uroRenderScale = 0.67}) 4
  readbackFullGfxPng rtDual (outDir </> "dual_res_067.png")
  vc2 <- readFullGfxValidationCounters rtDual
  destroyFullGraphicsRuntime rtDual

  let vvlErr = vc1.vcErrors + vc2.vcErrors
      vvlWarn = vc1.vcWarnings + vc2.vcWarnings
      hizOk = baseRes.fgfrCulledInstances > 0
      allTogglesOk = all (\(_, _, _, _, ok) -> ok) toggleResults
      allExtrasOk = all (\(_, _, _, _, ok) -> ok) extraResults
      overallOk = vvlErr == 0 && vvlWarn == 0 && hizOk && detOk && allTogglesOk && allExtrasOk
      mkEntry (n, s, mad, maxD, ok) =
        object
          [ "name" .= n
          , "ssim_8x8_vs_ultra" .= s
          , "mad_vs_ultra" .= mad
          , "max_delta" .= maxD
          , "delta_detected" .= ok
          ]
      report =
        object
          [ "ok" .= overallOk
          , "shader_stages" .= shRep.usrTotalStages
          , "max_push_constant_bytes" .= shRep.usrMaxPushConstantBytes
          , "resolution" .= (show w <> "x" <> show h)
          , "determinism_self_ssim" .= detSsim
          , "determinism_ok" .= detOk
          , "hiz_visible" .= baseRes.fgfrVisibleInstances
          , "hiz_total" .= baseRes.fgfrTotalInstances
          , "hiz_culled" .= baseRes.fgfrCulledInstances
          , "hiz_ok" .= hizOk
          , "gpu_timings_ms" .= baseRes.fgfrTimings
          , "dual_res_timings_ms" .= dualRes.fgfrTimings
          , "vvl_errors" .= vvlErr
          , "vvl_warnings" .= vvlWarn
          , "toggles_14" .= map mkEntry toggleResults
          , "toggles_extra" .= map mkEntry extraResults
          , "all_14_passed" .= allTogglesOk
          , "all_extra_passed" .= allExtrasOk
          ]
  BL.writeFile (outDir </> "ultra_verify_report.json") (encodePretty report)
  BL8.putStrLn (encodePretty report)
  unless overallOk $ do
    TIO.putStrLn
      ( "ULTRA VERIFY FAILED: vvl="
          <> T.pack (show vvlErr)
          <> "/"
          <> T.pack (show vvlWarn)
          <> " hiz_culled="
          <> T.pack (show baseRes.fgfrCulledInstances)
      )
    exitFailure
 where
  _ = "" :: Text
