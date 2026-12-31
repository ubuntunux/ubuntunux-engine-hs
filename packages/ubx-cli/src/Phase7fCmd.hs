-- | `ubx-cli phase7f-verify`: validates 4 Phase 7-F Slang overlay shaders,
-- `Ubx.Runtime.SceneLoader` loading `.scene`/`.hfield`/`.model`/`.matinst` purely via
-- `VirtualAssetIo` with `HotReloadBridge` reload generation tracking, native `1.0x` Korean HUD
-- & 3D `DebugWire` over `0.67x` internal 3D rendering, sharpness retention, and VVL `0/0`.
module Phase7fCmd
  ( runPhase7fVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Math (Aabb (..), Transform (..), Vec3 (..), Vec4 (..), v3Add)
import Ubx.Core.Schema (DebugPrimitive (..), Sprite2dDrawCmd (..), UiDrawCmd (..))
import Ubx.Render
import Ubx.Render.UltraOptions (UltraRenderOptions (..), stoneAgeUltraDefaults)
import Ubx.Runtime
import Ubx.Sim.World (defaultSimConfig, emptySimWorld)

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

renderSeqWithOverlay ::
  FullGraphicsRuntime ->
  Word32 ->
  Word32 ->
  UltraRenderOptions ->
  [(Vec3, Vec3, Vec4)] ->
  [T.Text] ->
  Int ->
  IO (FullGfxFrameResult, VS.Vector Word8)
renderSeqWithOverlay rt w h opts wires hudLines frames = do
  resetFullGfxTemporalHistory rt
  let go _st 0 lastRes = do
        rgba <- readbackFullGfxRgba rt
        pure (lastRes, rgba)
      go st n _ = do
        let (st', fi0) =
              stepShowcaseDirector
                (1.0 / 60.0)
                w
                h
                (emptyShowcaseInput {siUpdateOptions = Just (const opts)})
                st
            fi = fi0 {sfiWireSegments = wires, sfiHudLines = hudLines}
        res <- renderFullGfxFrame rt fi FullGfxHeadless
        go st' (n - 1) res
  go initialShowcaseState (max 1 frames) (FullGfxFrameResult emptyPassTimings 0 0 0)

runPhase7fVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase7fVerify projectRoot outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (shRep, _) <-
    loadPhase7fShaderSuite mSpirv projectRoot
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F SHADER FAIL: " <> e) >> exitFailure) pure
  (_, bundle) <-
    loadUltraShaderBundle mSpirv projectRoot
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F ULTRA SHADER FAIL: " <> e) >> exitFailure) pure

  (vfs, _) <-
    openProjectVfs projectRoot
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F VFS FAIL: " <> e) >> exitFailure) pure
  let sceneRel = "assets/scenes/dino_lancer_v/ep01_e03_miniature_city.scene"
  (loaded0, w0) <-
    loadSceneFromVfs vfs sceneRel (emptySimWorld defaultSimConfig)
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F SCENE FAIL: " <> e) >> exitFailure) pure
  br <- newHotReloadBridge
  _ <- bumpReloadGeneration br sceneRel 0.4
  (didReload, loaded, _) <-
    reloadSceneIfDirty vfs br loaded0 w0
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F RELOAD FAIL: " <> e) >> exitFailure) pure

  let hfieldMesh = maybe (LoadedMeshData [] []) buildHeightFieldMesh loaded.lsrHeightField
      hfieldOk = case loaded.lsrHeightField of
        Just _ -> not (null hfieldMesh.lmdIndices) && not (null hfieldMesh.lmdVertices)
        Nothing -> False
      camPos = initialShowcaseState.sdsCameraPos
      actorBoxes =
        [ ( i
          , Aabb
              (v3Add a.lsaTransform.trPosition (Vec3 (-0.8) 0.0 (-0.8)))
              (v3Add a.lsaTransform.trPosition (Vec3 0.8 2.2 0.8))
          , a.lsaTransform.trPosition
          )
        | (i, a) <- zip [0 :: Int ..] loaded.lsrActors
        ]
      selectedBox = case actorBoxes of
        ((_, bx, _) : _) -> Just bx
        [] -> Nothing
      prims =
        DebugLine (Vec3 (-6) 0.1 (-6)) (Vec3 6 0.1 6) (Vec4 0.35 1.0 0.45 1.0)
          : concat
            [ [ DebugAabb bx (Vec4 1.0 0.3 0.2 1.0)
              , DebugSphere (v3Add pos (Vec3 0 1.2 0)) 1.6 (Vec4 0.25 0.95 0.95 0.9)
              ]
            | (i, bx, pos) <- actorBoxes
            , i > 0
            ]
      wireSegs = buildDebugWireSegments prims camPos selectedBox
      wireVerts = buildDebugWireVertices prims camPos selectedBox
      uiCmds =
        [ UiDrawCmd (16, 14, 310, 60) (0, 0, 1, 1) (Vec4 0.06 0.08 0.14 0.82) Nothing 0
        , UiDrawCmd (26, 50, 168, 12) (0, 0, 1, 1) (Vec4 0.95 0.72 0.18 1.0) Nothing 1
        ]
      sprites =
        [Sprite2dDrawCmd (262, 44) (24, 24) (0, 0, 1, 1) (Vec4 0.96 0.42 0.24 0.95) "ui/icon_boss" 2 True]
      (_, uiIndices) = buildUiOverlayQuads uiCmds sprites
      hudLines =
        [ "초합체! 다이노 랜서 V · E-03 미니어처 도시"
        , "0.67x 3D + 1.0x HUD | SceneLoader"
        , "Reload Gen: "
            <> T.pack (show loaded.lsrReloadGeneration)
            <> " | Actors: "
            <> T.pack (show (length loaded.lsrActors))
        ]
  atlas <- buildTextFontAtlas 18 [T.unlines hudLines]
  let glyphsEmitted = length atlas.faGlyphs

  let dw = 640 :: Word32
      dh = 360 :: Word32
      dualCfg = mkDualResolutionConfig dw dh 0.67
      iw = dualCfg.drcInternalWidth
      ih = dualCfg.drcInternalHeight
      baseOpts = stoneAgeUltraDefaults {uroRenderScale = 0.67, uroShowHud = False, uroShowDebugWire = False}
      ovOpts = baseOpts {uroShowHud = True, uroShowDebugWire = True}

  rt <-
    createFullGraphicsRuntime
      (RendererConfig "ubx-phase7f-overlay" dw dh True True)
      projectRoot
      0.67
      bundle
      >>= either (\e -> TIO.putStrLn ("PHASE 7-F VK FAIL: " <> e) >> exitFailure) pure
  (_, imgNo) <- renderSeqWithOverlay rt dw dh baseOpts wireSegs hudLines 3
  readbackFullGfxPng rt (outDir </> "scene_067x_no_overlay.png")
  (ovRes, imgOv) <- renderSeqWithOverlay rt dw dh ovOpts wireSegs hudLines 3
  readbackFullGfxPng rt (outDir </> "scene_067x_native_1x_overlay.png")
  (_, imgRt) <- renderSeqWithOverlay rt dw dh ovOpts wireSegs hudLines 3
  vc <- readFullGfxValidationCounters rt
  destroyFullGraphicsRuntime rt

  let deltaSsim = computeBlockSsim8x8 dw dh imgNo imgOv
      repeatSsim = computeBlockSsim8x8 dw dh imgOv imgRt
      sharpOv = regionLaplacianSharpness dw dh imgOv 6 4 495 108
      sharpNo = regionLaplacianSharpness dw dh imgNo 6 4 495 108
      overallOk =
        shRep.p7fShadersCompiled == 4
          && shRep.p7fMaxPushConstantBytes <= 96
          && hfieldOk
          && length loaded.lsrActors >= 5
          && didReload
          && loaded.lsrReloadGeneration == 1
          && glyphsEmitted >= 10
          && not (null wireVerts)
          && not (null uiIndices)
          && deltaSsim < 0.98
          && repeatSsim >= 0.9999
          && sharpOv > sharpNo
          && vc.vcErrors == 0
          && vc.vcWarnings == 0
      report =
        object
          [ "phase" .= ("7-F" :: T.Text)
          , "ok" .= overallOk
          , "shader_suite" .= shRep
          , "scene_id" .= loaded.lsrSceneId
          , "actors_loaded" .= length loaded.lsrActors
          , "hfield_loaded" .= hfieldOk
          , "hfield_indices" .= length hfieldMesh.lmdIndices
          , "reload_generation" .= loaded.lsrReloadGeneration
          , "did_reload" .= didReload
          , "internal_resolution" .= (show iw <> "x" <> show ih)
          , "display_resolution" .= (show dw <> "x" <> show dh)
          , "glyphs_emitted" .= glyphsEmitted
          , "debug_wire_vertices" .= length wireVerts
          , "ui_indices" .= length uiIndices
          , "gpu_total_ms" .= ovRes.fgfrTimings.fgptTotalMs
          , "overlay_delta_ssim" .= deltaSsim
          , "repeat_golden_ssim" .= repeatSsim
          , "hud_region_sharpness_with_overlay" .= sharpOv
          , "hud_region_sharpness_no_overlay" .= sharpNo
          , "vvl_errors" .= vc.vcErrors
          , "vvl_warnings" .= vc.vcWarnings
          ]
  BL.writeFile (outDir </> "phase7f_report.json") (encodePretty report)
  BL8.putStrLn (encodePretty report)
  unless overallOk $ do
    TIO.putStrLn
      ( "PHASE 7-F VERIFY FAILED: delta="
          <> T.pack (show deltaSsim)
          <> " repeat="
          <> T.pack (show repeatSsim)
          <> " sharpOv="
          <> T.pack (show sharpOv)
          <> " sharpNo="
          <> T.pack (show sharpNo)
          <> " vvl="
          <> T.pack (show vc.vcErrors)
          <> "/"
          <> T.pack (show vc.vcWarnings)
      )
    exitFailure
