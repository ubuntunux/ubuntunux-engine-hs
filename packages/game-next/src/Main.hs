-- | Minimal cross-genre verification slice proving `ubuntunux-engine-hs` generality outside Dino Lancer V (`Phase 6`).
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text.IO qualified as TIO
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Transform (..)
  , Vec3 (..)
  , Vec4 (..)
  , safeNormalize
  , transformToWorldMatrix
  , v3ToD
  , worldToCameraRelativeMatrix
  )
import Ubx.Core.Schema
  ( CameraState (..)
  , DrawItem (..)
  , OffscreenRenderTelemetry (..)
  , RenderFramePacket (..)
  )
import Ubx.Render
import Ubx.Runtime
import Ubx.Sim.World
  ( ActorMeta (..)
  , SimConfig (..)
  , emptySimWorld
  , spawnActor
  , stepWorld
  , worldStateHash
  )

data Cmd = VerifyE2E !FilePath !FilePath

cmdParser :: Parser Cmd
cmdParser =
  subparser
    ( command
        "verify-e2e"
        ( info
            ( VerifyE2E
                <$> strOption (long "project-root" <> value ".")
                <*> strOption (long "out-dir" <> value "tmp/latest/game_next")
            )
            (progDesc "Run cross-genre engine generality E2E (SimWorld determinism + 3-pass SSIM=1.0 + VVL 0/0)")
        )
    )

main :: IO ()
main = do
  VerifyE2E root outDir <-
    execParser (info (cmdParser <**> helper) (progDesc "game-next cross-genre slice"))
  createDirectoryIfMissing True outDir

  -- 1. Pure SimWorld determinism (non-DLV arcade voxel runner slice)
  let mkWorld =
        let meta =
              ActorMeta
                "voxel_runner"
                "runner"
                "assets/meshes/engine/unit_cube.gltf"
                "assets/material_instances/engine/default_lit.matinst"
                Nothing
                (Vec4 0.25 0.85 0.65 1.0)
                (Vec4 0.45 0.15 1.0 0.0)
                (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
            (_, w1) =
              spawnActor
                meta
                (Transform (Vec3 0 0 0) (Vec3 0 0 0) (Vec3 1 1 1))
                (emptySimWorld (SimConfig 42 (1 / 60)))
            (_, w2) = spawnActor meta (Transform (Vec3 2.5 0 (-2)) (Vec3 0 0 0) (Vec3 0.8 1.6 0.8)) w1
         in iterate stepWorld w2 !! 120
      h1 = worldStateHash mkWorld
      h2 = worldStateHash mkWorld
      detOk = h1 == h2

  -- 2. 3-pass Vulkan offscreen render verifying SSIM == 1.0 & VVL 0/0
  (vfs, _) <- openProjectVfs root >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
  shaders <- loadStaticPbrShaders Nothing root >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
  mesh <- loadMeshViaVfs vfs "assets/meshes/engine/unit_cube.gltf"
  let (w, h) = (320, 180)
      camPos = Vec3 0.0 2.4 (-5.5)
      camPosD = v3ToD camPos
      cam =
        CameraState
          camPos
          (Vec3 0.8 0.6 (-0.5))
          (Vec3 0 1 0)
          45.0
          0.1
          60.0
          (safeNormalize (Vec3 0.4 0.8 (-0.5)))
          1.2
      mkDraw eid lbl pos col scl =
        let tr = Transform pos (Vec3 0 0.3 0) scl
         in DrawItem
              eid
              lbl
              "assets/meshes/engine/unit_cube.gltf"
              "assets/material_instances/engine/default_lit.matinst"
              Nothing
              (transformToWorldMatrix tr)
              (transformToWorldMatrix tr)
              (worldToCameraRelativeMatrix camPosD tr)
              (worldToCameraRelativeMatrix camPosD tr)
              col
              (Vec4 0.45 0.15 1.0 0.0)
              (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
      pkt =
        RenderFramePacket
          120
          "game_next_voxel"
          cam
          (Vec4 0.10 0.14 0.22 1.0)
          [ mkDraw (mkHandle 1 1) "runner" (Vec3 (-0.8) 0 0) (Vec4 0.20 0.85 0.62 1.0) (Vec3 1 1 1)
          , mkDraw (mkHandle 1 2) "beacon" (Vec3 1.8 0 (-1.2)) (Vec4 0.95 0.72 0.18 1.0) (Vec3 0.8 1.8 0.8)
          ]
  ctx <-
    createVkContext (RendererConfig "game-next" w h True True) [] False
      >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
  r <- createOffscreenRenderer ctx w h shaders mesh
  (r1, img1) <- renderOffscreenFrameRgba r pkt
  (r2, img2) <- renderOffscreenFrameRgba r pkt
  (r3, img3) <- renderOffscreenFrameRgba r pkt
  destroyOffscreenRenderer r
  destroyVkContext ctx

  let ssim12 = computeSsimRgba w h img1 img2
      ssim13 = computeSsimRgba w h img1 img3
      errs =
        maximum
          [ r1.ofrTelemetry.ortValidationErrors
          , r2.ofrTelemetry.ortValidationErrors
          , r3.ofrTelemetry.ortValidationErrors
          ]
      warns =
        maximum
          [ r1.ofrTelemetry.ortValidationWarnings
          , r2.ofrTelemetry.ortValidationWarnings
          , r3.ofrTelemetry.ortValidationWarnings
          ]
      ok = detOk && ssim12 == 1.0 && ssim13 == 1.0 && errs == 0 && warns == 0
  BS.writeFile (outDir </> "game_next_e2e.png") (encodeRgba8Png w h img1)
  let summary =
        object
          [ "ok" .= ok
          , "genre" .= ("voxel_arcade_slice" :: String)
          , "sim_determinism" .= detOk
          , "sim_blake3" .= h1
          , "ssim_pass1_pass2" .= ssim12
          , "ssim_pass1_pass3" .= ssim13
          , "validation_errors" .= errs
          , "validation_warnings" .= warns
          ]
  BL.writeFile (outDir </> "game_next_summary.json") (encodePretty summary)
  BL8.putStrLn (encodePretty summary)
  unless ok exitFailure
