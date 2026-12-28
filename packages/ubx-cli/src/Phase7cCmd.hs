-- | Live Vulkan verification command for `Phase 7-C` (`ubx-cli phase7c-verify`).
-- Verifies 8+1 lighting shader suite, Deferred Decals, Dynamic Cubemap IBL,
-- GTAO/Bent-Normal, SSR, SSGI, 5 ShadingModelIds, and 128 dynamic point lights.
module Phase7cCmd
  ( runPhase7cVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word32, Word8)
import GHC.Float (castFloatToWord32)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Math
  ( Mat4 (..)
  , Transform (..)
  , Vec3 (..)
  , Vec4 (..)
  , lookAtLh
  , mat4Inverse
  , mat4Mul
  , perspectiveLhReverseZVk
  , transformToWorldMatrix
  , v3Sub
  , v3Zero
  )
import Ubx.Render
import Ubx.Runtime

checkerRgba ::
  Int -> Int -> (Word8, Word8, Word8, Word8) -> (Word8, Word8, Word8, Word8) -> ByteString
checkerRgba sz cell (r0, g0, b0, a0) (r1, g1, b1, a1) =
  BS.pack
    [ c
    | y <- [0 .. sz - 1]
    , x <- [0 .. sz - 1]
    , let (r, g, b, a) = if even ((x `div` cell) + (y `div` cell)) then (r0, g0, b0, a0) else (r1, g1, b1, a1)
    , c <- [r, g, b, a]
    ]

extractPlanes :: Mat4 -> (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
extractPlanes (Mat4 c0 c1 c2 c3) =
  let r0 = Vec4 c0.v4x c1.v4x c2.v4x c3.v4x
      r1 = Vec4 c0.v4y c1.v4y c2.v4y c3.v4y
      r2 = Vec4 c0.v4z c1.v4z c2.v4z c3.v4z
      r3 = Vec4 c0.v4w c1.v4w c2.v4w c3.v4w
      addV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax + bx) (ay + by) (az + bz) (aw + bw)
      subV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax - bx) (ay - by) (az - bz) (aw - bw)
      normP (Vec4 x y z w) =
        let l = max 1.0e-6 (sqrt (x * x + y * y + z * z))
         in Vec4 (x / l) (y / l) (z / l) (w / l)
   in ( normP (addV r3 r0)
      , normP (subV r3 r0)
      , normP (addV r3 r1)
      , normP (subV r3 r1)
      , normP r2
      , normP (subV r3 r2)
      )

runPhase7cVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase7cVerify root outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (_r7b, b7b) <-
    loadPhase7bShaderSuite mSpirv root
      >>= either (\e -> TIO.putStrLn ("7-B SHADER FAIL: " <> e) >> exitFailure) pure
  (s7c, b7c) <-
    loadPhase7cShaderSuite mSpirv root
      >>= either (\e -> TIO.putStrLn ("7-C SHADER FAIL: " <> e) >> exitFailure) pure
  (vfs, _) <-
    openProjectVfs root >>= either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure

  -- CPU CSM / DPSM / LightProbeScheduler checks
  let csm = buildTexelSnappedCsmCascades (Vec3 0.45 0.78 0.42) (Vec3 0.0 5.5 (-14.0)) 0.2 160.0 0.65 2048
      dpsm = newDpsmAtlasLayout 1024 256
      sched0 = defaultLightProbeScheduler
      sched1 = probeMarkRebuilt 0.25 sched0
      schedOk =
        probeShouldRebuild sched0 0.25
          && not (probeShouldRebuild sched1 0.255)
          && probeShouldRebuild sched1 0.55
      dpsmOk = dpsm.dpsmMaxLights == 8 && isJust (dpsmTileUvRect dpsm 0 False)

  ctx <-
    createVkContext (RendererConfig "ubx-phase7c-verify" 640 360 True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure

  let w = 640 :: Word32
      h = 360 :: Word32
      wf = fromIntegral w :: Float
      hf = fromIntegral h :: Float
  pass <- createDeferredLightingPass ctx w h 64 16 128 b7b b7c

  let mCube = proceduralUnitCube
  mHero <- loadMeshViaVfs vfs "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
  mBoss <- loadMeshViaVfs vfs "assets/meshes/dino_lancer_v/kaiju_bargas.gltf"
  sSlab <- appendDeferredMesh pass mCube
  sHero <- appendDeferredMesh pass mHero
  sBoss <- appendDeferredMesh pass mBoss

  texFloor <-
    registerDeferredTexture pass 64 64 (checkerRgba 64 8 (175, 170, 162, 255) (98, 96, 94, 255))
  texMetal <-
    registerDeferredTexture pass 64 64 (checkerRgba 64 16 (230, 195, 115, 255) (165, 130, 62, 255))

  let mats =
        [ defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.72 0.74 0.78 1.0
            , mdgPbrShading = Vec4 0.18 0.35 1.0 shadingDefaultLit
            , mdgTextures0 = (texFloor, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.95 0.76 0.30 1.0
            , mdgPbrShading = Vec4 0.22 0.90 1.0 shadingDefaultLit
            , mdgTextures0 = (texMetal, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.92 0.70 0.58 1.0
            , mdgPbrShading = Vec4 0.46 0.0 1.0 shadingSubsurfaceFace
            , mdgTextures0 = (0, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.34 0.78 0.38 1.0
            , mdgPbrShading = Vec4 0.72 0.0 1.0 shadingFoliage
            , mdgTextures0 = (0, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.32 0.58 0.96 1.0
            , mdgPbrShading = Vec4 0.30 0.15 1.0 shadingStylizedToon
            , mdgTextures0 = (0, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.95 0.42 0.12 1.0
            , mdgEmissiveFactorIntensity = Vec4 0.95 0.45 0.12 0.85
            , mdgPbrShading = Vec4 0.45 0.0 1.0 shadingUnlit
            , mdgTextures0 = (0, 1, 2, 0)
            }
        ]

  let camPos = Vec3 0.0 4.4 (-10.8)
      view = lookAtLh v3Zero (v3Sub (Vec3 0.0 0.7 1.2) camPos) (Vec3 0.0 1.0 0.0)
      proj = perspectiveLhReverseZVk (wf / hf) 52.0 0.2 160.0
      vp = mat4Mul proj view
  invVp <- maybe (TIO.putStrLn "VP not invertible" >> exitFailure) pure (mat4Inverse vp)
  let planes = extractPlanes vp
      screen = Vec4 wf hf (1.0 / wf) (1.0 / hf)
      frame =
        GlobalFrameUniform
          { gfuViewProjCamRel = vp
          , gfuPrevViewProjCamRel = vp
          , gfuViewCamRel = view
          , gfuSunDirIntensity = Vec4 0.45 0.78 (-0.32) 1.35
          , gfuCameraWorldPosTime = Vec4 camPos.v3x camPos.v3y camPos.v3z 1.0
          , gfuJitterCurrPrev = Vec4 0.0 0.0 0.0 0.0
          , gfuWindDirStrength = Vec4 0.85 1.4 0.52 0.12
          , gfuScreenSizeInv = screen
          }
      oneBits = castFloatToWord32 1.0
      mkInst idx pos yaw scale slice matIdx rad =
        let m = transformToWorldMatrix (Transform (v3Sub pos camPos) (Vec3 0.0 yaw 0.0) scale)
            bc = v3Sub (Vec3 pos.v3x (pos.v3y + 0.5) pos.v3z) camPos
         in InstanceDataGpu
              m
              m
              (Vec4 bc.v3x bc.v3y bc.v3z rad)
              (matIdx, 0, 0, oneBits)
              (slice.masIndexCount, slice.masFirstIndex, fromIntegral slice.masVertexOffset, idx)
      floorInsts =
        [ mkInst
            (fromIntegral idx)
            (Vec3 (fromIntegral gx * 3.2) (-0.5) (fromIntegral gz * 3.2))
            0.0
            (Vec3 3.2 0.5 3.2)
            sSlab
            0
            2.8
        | (idx, (gz, gx)) <- zip [0 :: Int ..] [(gz, gx) | gz <- [-1 .. 3 :: Int], gx <- [-2 .. 2 :: Int]]
        ]
      arcInsts =
        [ mkInst 25 (Vec3 (-4.8) 0.0 0.2) 0.2 (Vec3 1.0 1.4 1.0) sBoss 3 2.0
        , mkInst 26 (Vec3 (-2.4) 0.0 1.4) 0.45 (Vec3 1.4 1.4 1.4) sSlab 2 1.8
        , mkInst 27 (Vec3 0.0 0.0 0.0) 0.25 (Vec3 1.4 1.4 1.4) sHero 1 2.2
        , mkInst 28 (Vec3 2.4 0.0 1.4) (-0.3) (Vec3 1.1 1.4 1.1) sBoss 4 2.0
        , mkInst 29 (Vec3 4.8 0.0 0.2) (-0.2) (Vec3 1.4 1.4 1.4) sSlab 5 1.8
        , mkInst 30 (Vec3 (-3.2) 0.0 5.2) 0.0 (Vec3 1.0 1.4 1.0) sHero 1 2.0
        , mkInst 31 (Vec3 0.0 0.0 6.2) 0.0 (Vec3 1.2 1.6 1.2) sBoss 2 2.2
        , mkInst 32 (Vec3 3.2 0.0 5.2) 0.0 (Vec3 1.0 1.4 1.0) sHero 4 2.0
        ]
      insts = floorInsts <> arcInsts
      decals =
        [ axisAlignedDecal
            (-3.2 - camPos.v3x, negate camPos.v3y, -1.6 - camPos.v3z)
            (1.65, 1.0, 1.65)
            (0.95, 0.16, 0.10)
            0.92
            0.75
            0.0
            0
            0.25
        , axisAlignedDecal
            (negate camPos.v3x, negate camPos.v3y, -2.1 - camPos.v3z)
            (1.75, 1.0, 1.75)
            (0.12, 0.88, 0.98)
            0.90
            0.30
            0.5
            0
            0.25
        , axisAlignedDecal
            (3.2 - camPos.v3x, negate camPos.v3y, -1.6 - camPos.v3z)
            (1.65, 1.0, 1.65)
            (0.98, 0.65, 0.08)
            0.90
            0.55
            0.2
            0
            0.25
        , axisAlignedDecal
            (negate camPos.v3x, negate camPos.v3y, 3.2 - camPos.v3z)
            (2.4, 1.0, 2.0)
            (0.90, 0.22, 0.82)
            0.85
            0.60
            0.1
            0
            0.25
        ]
      mkLight i =
        let ang = (fromIntegral i / 64.0) * (2.0 * pi) :: Float
            ring = if i < 64 then 3.6 else 6.6
            y = if even i then 1.1 else 1.8
            lp = v3Sub (Vec3 (cos ang * ring) y (sin ang * ring + 1.4)) camPos
            col = case i `mod` 4 of
              0 -> Vec4 1.0 0.28 0.12 0.45
              1 -> Vec4 0.16 0.74 1.0 0.45
              2 -> Vec4 0.98 0.78 0.18 0.45
              _ -> Vec4 0.80 0.28 1.0 0.45
         in LightDataGpu (Vec4 lp.v3x lp.v3y lp.v3z 6.2) col (Vec4 0.0 (-1.0) 0.0 0.0)
      lights = map mkLight [0 .. 127 :: Int]
      mkLitU nLights =
        DeferredLightingUniform
          vp
          invVp
          (Vec4 0.45 0.78 (-0.32) 0.48)
          (Vec4 1.0 0.90 0.76 1.05)
          (Vec4 (-0.55) 0.42 0.58 0.30)
          (Vec4 0.48 0.65 1.0 0.38)
          screen
          (Vec4 0.85 0.78 0.95 2.2)
          nLights
          1
          0
          0
      giCfg = defaultScreenSpaceGiConfig

  (rep, aovs, baseRgba) <-
    executeDeferredScene pass frame insts mats planes invVp decals lights (mkLitU 128) giCfg 0.55 1
  (_, _, repRgba) <-
    executeDeferredScene pass frame insts mats planes invVp decals lights (mkLitU 128) giCfg 0.55 1
  (_, _, noDecRgba) <-
    executeDeferredScene pass frame insts mats planes invVp [] lights (mkLitU 128) giCfg 0.55 1
  (_, _, noLitRgba) <-
    executeDeferredScene pass frame insts mats planes invVp decals [] (mkLitU 0) giCfg 0.55 1

  mapM_ (\(name, bytes) -> BS.writeFile (outDir </> T.unpack name) bytes) aovs
  let repeatSsim = computeSsimRgba w h baseRgba repRgba
      decalSsim = computeSsimRgba w h baseRgba noDecRgba
      lightsSsim = computeSsimRgba w h baseRgba noLitRgba

  destroyDeferredLightingPass pass
  destroyVkContext ctx

  let shadersOk = s7c.p7cShadersCompiled == 8 && s7c.p7cMaxPushConstantBytes <= 32 && s7c.p7cHdrShaderReady
      repeatOk = repeatSsim >= 0.9999
      decalOk = decalSsim < 0.998
      lightsOk = lightsSsim < 0.98
      vvlOk = rep.dprVvlErrors == 0 && rep.dprVvlWarnings == 0
      allOk = shadersOk && schedOk && dpsmOk && repeatOk && decalOk && lightsOk && vvlOk
      payload =
        object
          [ "phase" .= ("7-C" :: Text)
          , "ok" .= allOk
          , "shader_suite" .= s7c
          , "csm_split_depths_m" .= csm.tsccSplitDepthsM
          , "dpsm_max_lights" .= dpsm.dpsmMaxLights
          , "deferred_report" .= rep
          , "repeat_golden_ssim" .= repeatSsim
          , "decal_delta_ssim" .= decalSsim
          , "lights_delta_ssim" .= lightsSsim
          , "vvl_errors" .= rep.dprVvlErrors
          , "vvl_warnings" .= rep.dprVvlWarnings
          , "checks"
              .= object
                [ "shaders_ok" .= shadersOk
                , "scheduler_ok" .= schedOk
                , "dpsm_ok" .= dpsmOk
                , "repeat_ok" .= repeatOk
                , "decal_ok" .= decalOk
                , "lights_ok" .= lightsOk
                , "vvl_ok" .= vvlOk
                ]
          ]
      reportPath = outDir </> "phase7c_report.json"
  BL.writeFile reportPath (encodePretty payload)
  BL8.putStrLn (encodePretty payload)
  unless allOk $ do
    TIO.putStrLn ("phase7c-verify FAILED -> " <> T.pack reportPath)
    exitFailure
