-- | Companion handler module for `ubx-cli` keeping `Main.hs` well below 600 LOC.
module ExtraCommands
  ( runIngestRaw
  , runLiveLinkSmoke
  , runStudioCommand
  , runGraphExecTest
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Either (isRight)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Transform (..)
  , Vec3 (..)
  , Vec4 (..)
  , transformToWorldMatrix
  , v3ToD
  , v3Zero
  , worldToCameraRelativeMatrix
  )
import Ubx.Core.Schema (CameraState (..), DrawItem (..), RenderFramePacket (..))
import Ubx.Render
import Ubx.Runtime

runIngestRaw :: FilePath -> Text -> FilePath -> FilePath -> IO ()
runIngestRaw root meshLogical outPng outJson = do
  (vfs, _) <-
    openProjectVfs root >>= either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure
  shaders <-
    loadStaticPbrShaders Nothing root
      >>= either (\e -> TIO.putStrLn ("SHADER FAIL: " <> e) >> exitFailure) pure
  mesh <- loadMeshViaVfs vfs meshLogical
  ctx <-
    createVkContext (RendererConfig "ubx-ingest-raw" 320 180 True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure
  r <- createOffscreenRenderer ctx 320 180 shaders mesh
  (png, avgMs, errs, warns) <- renderTurnaroundSheet4 r (Vec4 0.80 0.18 0.14 1.0)
  destroyOffscreenRenderer r
  destroyVkContext ctx
  createDirectoryIfMissing True (takeDirectory outPng)
  createDirectoryIfMissing True (takeDirectory outJson)
  BS.writeFile outPng png
  let report =
        object
          [ "mesh" .= meshLogical
          , "out_png" .= outPng
          , "avg_gpu_ms" .= avgMs
          , "validation_errors" .= errs
          , "validation_warnings" .= warns
          , "ok" .= (errs == 0 && warns == 0)
          ]
  BL.writeFile outJson (encodePretty report)
  BL8.putStrLn (encodePretty report)
  unless (errs == 0 && warns == 0) exitFailure

runLiveLinkSmoke :: IO ()
runLiveLinkSmoke = do
  srv <- startLiveLinkServer 0
  let msgs =
        [ ObjectTransformUpdate "tyranno_lancer" [0, 0, -4.5]
        , LightUpdate "studio_key" 4000.0 1.25
        , FxParamUpdate "pyro_explosion" "burst_scale" 1.2
        , AssetExported "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
        ]
  res <- mapM (sendLiveLinkNdjson srv.llsPort) msgs
  threadDelay 40000
  got <- readLiveLinkMessages srv
  stopLiveLinkServer srv
  let ok = all isRight res && length got == 4
  BL8.putStrLn (encodePretty (object ["port" .= srv.llsPort, "received" .= length got, "ok" .= ok]))
  unless ok exitFailure

runStudioCommand :: FilePath -> Int -> Bool -> IO ()
runStudioCommand root port selfTest = do
  if selfTest
    then do
      res <- runStudioSelfTest root
      BL8.putStrLn
        $ encodePretty
        $ object
          [ "ok" .= res.sstOk
          , "port" .= res.sstPort
          , "http_200" .= res.sstHttpStatusOk
          , "html_no_placeholder_left" .= res.sstHtmlNoPlaceholderLeft
          , "ws_snapshot" .= res.sstWsSnapshotReceived
          , "ws_param_updated" .= res.sstWsParamUpdated
          , "ws_preset_applied" .= res.sstWsPresetApplied
          , "final_generation" .= res.sstFinalGeneration
          ]
      unless res.sstOk exitFailure
    else do
      srv <- startStudioServer root port
      TIO.putStrLn ("StudioServer listening on http://127.0.0.1:" <> T.pack (show srv.stsPort))
      threadDelay 600000000
      stopStudioServer srv

runGraphExecTest :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runGraphExecTest root outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (vfs, _) <-
    openProjectVfs root >>= either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure
  pbrSh <-
    loadStaticPbrShaders mSpirv root
      >>= either (\e -> TIO.putStrLn ("PBR SH: " <> e) >> exitFailure) pure
  sprSh <-
    loadGraphicsShaderPair "sprite_2d" mSpirv root
      >>= either (\e -> TIO.putStrLn ("SPR SH: " <> e) >> exitFailure) pure
  postSh <-
    loadComputeShader "lookdev_postfx" mSpirv root
      >>= either (\e -> TIO.putStrLn ("POST SH: " <> e) >> exitFailure) pure
  let (w, h) = (1280, 720)
  mesh <- loadMeshViaVfs vfs "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
  atlas <- buildTextFontAtlas 20 ["초합체! 다이노 랜서 V · GPU RenderGraph 6-Pass"]
  ctx <-
    createVkContext (RendererConfig "ubx-graphexec" w h True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure
  mc <- newGpuMeshCache ctx (64 * 1024 * 1024) mesh
  preloadMeshesFromVfs
    vfs
    mc
    [ "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
    , "assets/meshes/dino_lancer_v/ptera_wing.gltf"
    , "assets/meshes/dino_lancer_v/tricera_guard.gltf"
    , "assets/meshes/dino_lancer_v/kaiju_bargas.gltf"
    , "assets/meshes/dino_lancer_v/e03_base_tower.gltf"
    ]
  ge <- createGraphExecutor ctx w h pbrSh sprSh postSh atlas
  let cam =
        CameraState
          (Vec3 0 5.5 (-16.0))
          (Vec3 0 1.8 0)
          (Vec3 0 1 0)
          55.0
          0.1
          200.0
          (Vec3 0.45 0.72 (-0.52))
          1.35
      camD = v3ToD cam.camPosition
      mkDraw idx lbl mp pos col =
        let tr = Transform pos v3Zero (Vec3 1 1 1)
         in DrawItem
              (mkHandle idx 1)
              lbl
              mp
              "assets/material_instances/engine/default_lit.matinst"
              Nothing
              (transformToWorldMatrix tr)
              (transformToWorldMatrix tr)
              (worldToCameraRelativeMatrix camD tr)
              (worldToCameraRelativeMatrix camD tr)
              col
              (Vec4 0.4 0.5 1.0 0.0)
              (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 2 0.5))
      pkt =
        RenderFramePacket
          1
          "0000"
          cam
          (Vec4 0.22 0.30 0.42 1.0)
          [ mkDraw
              1
              "tyranno"
              "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
              (Vec3 0 0 (-4.5))
              (Vec4 0.80 0.18 0.14 1.0)
          , mkDraw
              2
              "ptera"
              "assets/meshes/dino_lancer_v/ptera_wing.gltf"
              (Vec3 4 0 (-5.0))
              (Vec4 0.92 0.76 0.18 1.0)
          , mkDraw
              3
              "tricera"
              "assets/meshes/dino_lancer_v/tricera_guard.gltf"
              (Vec3 (-4) 0 (-5.0))
              (Vec4 0.16 0.40 0.74 1.0)
          , mkDraw
              4
              "bargas"
              "assets/meshes/dino_lancer_v/kaiju_bargas.gltf"
              (Vec3 0 0 3.0)
              (Vec4 0.26 0.28 0.32 1.0)
          , mkDraw
              5
              "tower"
              "assets/meshes/dino_lancer_v/e03_base_tower.gltf"
              (Vec3 7 0 6.0)
              (Vec4 0.58 0.57 0.55 1.0)
          ]
      graph =
        compileRenderGraph
          ( Set.fromList
              [FeatureZPrepass, FeatureShadow, FeatureMainPbr, FeatureSprite2d, FeatureLookDevPostFx, FeatureUi]
          )
      pcParams = lookdevSettingsToComputeParams w h defaultTokusatsuFilmSettings
  out0 <-
    runCoreGraphOffscreen
      ge
      graph
      mc
      pkt
      defaultTokusatsuFilmSettings
      0.25
      "초합체! 다이노 랜서 V · GPU RenderGraph 6-Pass"
  let cpuRef = applyLookDevComputeCpuRef pcParams out0.geoHdrRgba
      ssimGpuVsCpu = computeSsimRgba w h out0.geoPostFxRgba cpuRef
  frameTimes <-
    mapM
      ( \i -> do
          t0 <- getMonotonicTimeNSec
          (gpuMs, _) <-
            runCoreGraphFastFrame
              ge
              graph
              mc
              pkt
              defaultTokusatsuFilmSettings
              (fromIntegral i * 0.08)
              "초합체! 다이노 랜서 V · GPU RenderGraph 6-Pass"
          t1 <- getMonotonicTimeNSec
          pure (gpuMs, fromIntegral (t1 - t0) / 1.0e6 :: Double)
      )
      [1 .. 10 :: Int]
  let avgGpuMs = sum (map fst frameTimes) / 10.0
      avgWallMs = sum (map snd frameTimes) / 10.0
  BS.writeFile (outDir </> "graphexec_core_6pass.png") out0.geoFinalPng
  optRes <-
    verifyOptionalRenderPasses ctx mSpirv root
      >>= either (\e -> TIO.putStrLn ("OPT FAIL: " <> e) >> exitFailure) pure
  destroyGraphExecutor ge
  destroyGpuMeshCache mc
  destroyVkContext ctx
  let errs = max out0.geoCounters.vcErrors optRes.oprValidationErrors
      warns = max out0.geoCounters.vcWarnings optRes.oprValidationWarnings
      ok =
        ssimGpuVsCpu >= 0.98
          && errs == 0
          && warns == 0
          && optRes.oprHizVisibleCount > 0
          && avgGpuMs <= 16.6
      rep =
        object
          [ "ok" .= ok
          , "resolution" .= ("1280x720" :: Text)
          , "executed_passes" .= out0.geoExecutedPasses
          , "culled_features" .= graph.crgCulledFeatures
          , "gpu_vs_cpu_postfx_ssim" .= ssimGpuVsCpu
          , "avg_gpu_frame_ms" .= avgGpuMs
          , "avg_wall_frame_ms" .= avgWallMs
          , "optional_passes" .= optRes
          , "out_png" .= (outDir </> "graphexec_core_6pass.png")
          , "validation_errors" .= errs
          , "validation_warnings" .= warns
          ]
  BL.writeFile (outDir </> "graphexec_summary.json") (encodePretty rep)
  BL8.putStrLn (encodePretty rep)
  unless ok exitFailure
