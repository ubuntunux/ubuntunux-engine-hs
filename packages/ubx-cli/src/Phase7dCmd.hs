-- | Live Vulkan verification command for `Phase 7-D` (`ubx-cli phase7d-verify`).
-- Verifies 11+1 Environment/Water/FX shader suite, Bruneton 3-LUT sky (Day/Twilight/Night),
-- 3D Froxel Volumetric Fog delta, Shared-Memory FFT Ocean displacement/foam,
-- unified `water_surface.slang` (lake + waterfall), and `forward_stylized_fx.slang`.
module Phase7dCmd
  ( runPhase7dVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word32)
import GHC.Float (castFloatToWord32)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Math
  ( Transform (..)
  , Vec2 (..)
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

buildBoxMesh :: Float -> Float -> Float -> LoadedMeshData
buildBoxMesh sx sy sz =
  let hx = sx * 0.5
      hy = sy * 0.5
      hz = sz * 0.5
      quad (p0, p1, p2, p3) n =
        (
          [ StaticVertex p0 n (Vec2 0 0)
          , StaticVertex p1 n (Vec2 1 0)
          , StaticVertex p2 n (Vec2 1 1)
          , StaticVertex p3 n (Vec2 0 1)
          ]
        , [0, 1, 2, 0, 2, 3]
        )
      qs =
        [ quad
            (Vec3 (-hx) (-hy) (-hz), Vec3 (-hx) hy (-hz), Vec3 hx hy (-hz), Vec3 hx (-hy) (-hz))
            (Vec3 0 0 (-1))
        , quad
            (Vec3 hx (-hy) hz, Vec3 hx hy hz, Vec3 (-hx) hy hz, Vec3 (-hx) (-hy) hz)
            (Vec3 0 0 1)
        , quad
            (Vec3 (-hx) (-hy) hz, Vec3 (-hx) hy hz, Vec3 (-hx) hy (-hz), Vec3 (-hx) (-hy) (-hz))
            (Vec3 (-1) 0 0)
        , quad
            (Vec3 hx (-hy) (-hz), Vec3 hx hy (-hz), Vec3 hx hy hz, Vec3 hx (-hy) hz)
            (Vec3 1 0 0)
        , quad
            (Vec3 (-hx) hy (-hz), Vec3 (-hx) hy hz, Vec3 hx hy hz, Vec3 hx hy (-hz))
            (Vec3 0 1 0)
        , quad
            (Vec3 (-hx) (-hy) hz, Vec3 (-hx) (-hy) (-hz), Vec3 hx (-hy) (-hz), Vec3 hx (-hy) hz)
            (Vec3 0 (-1) 0)
        ]
      go _ [] vs is = LoadedMeshData vs is
      go b ((qv, qi) : rest) vs is =
        go (b + fromIntegral (length qv)) rest (vs <> qv) (is <> map (+ b) qi)
   in go 0 qs [] []

buildCylinderMesh :: Float -> Float -> Float -> Int -> LoadedMeshData
buildCylinderMesh radius height centerY segs =
  let hy = height * 0.5
      botY = centerY - hy
      topY = centerY + hy
      ring i =
        let a = (fromIntegral i / fromIntegral segs) * (2.0 * pi) :: Float
            u = fromIntegral i / fromIntegral segs
         in (cos a, sin a, u)
      mkVerts i =
        let (cx, sz, u) = ring i
            n = Vec3 cx 0 sz
         in [ StaticVertex (Vec3 (cx * radius) botY (sz * radius)) n (Vec2 u 0)
            , StaticVertex (Vec3 (cx * radius) topY (sz * radius)) n (Vec2 u 1)
            ]
      sideVs = concatMap mkVerts [0 .. segs]
      sideIs =
        concat
          [ let b = fromIntegral (i * 2) :: Word32
             in [b, b + 1, b + 3, b, b + 3, b + 2]
          | i <- [0 .. segs - 1]
          ]
   in LoadedMeshData sideVs sideIs

runPhase7dVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase7dVerify root outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (_r7b, b7b) <-
    loadPhase7bShaderSuite mSpirv root
      >>= either (\e -> TIO.putStrLn ("7-B SHADER FAIL: " <> e) >> exitFailure) pure
  (s7d, b7d) <-
    loadPhase7dShaderSuite mSpirv root
      >>= either (\e -> TIO.putStrLn ("7-D SHADER FAIL: " <> e) >> exitFailure) pure

  let w = 640 :: Word32
      h = 360 :: Word32
      wf = fromIntegral w :: Float
      hf = fromIntegral h :: Float
      rgPasses = phase7dRenderGraphPasses

  ctx <-
    createVkContext (RendererConfig "ubx-phase7d-verify" w h True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure
  pass <- createEnvironmentScenePass ctx w h 32 b7b b7d

  sBasin <- appendEnvMesh pass (buildBoxMesh 18.0 0.4 18.0)
  sCliff <- appendEnvMesh pass (buildBoxMesh 9.0 4.2 3.0)
  sPillar <- appendEnvMesh pass (buildCylinderMesh 0.95 4.5 2.25 16)
  sWater <- appendEnvMesh pass (buildBoxMesh 17.5 0.05 17.5)
  sWaterfall <- appendEnvMesh pass (buildBoxMesh 2.4 4.1 0.14)
  sAura <- appendEnvMesh pass (buildCylinderMesh 1.45 3.2 1.6 20)

  let mats =
        [ defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.36 0.34 0.30 1.0
            , mdgPbrShading = Vec4 0.85 0.05 1.0 shadingDefaultLit
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.28 0.25 0.23 1.0
            , mdgPbrShading = Vec4 0.88 0.05 1.0 shadingDefaultLit
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.20 0.72 0.85 1.0
            , mdgSurfaceParams0 = waterSurfaceParams WaterLake
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.65 0.88 0.98 1.0
            , mdgSurfaceParams0 = waterSurfaceParams WaterWaterfall
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 1.0 0.38 0.08 1.0
            , mdgEmissiveFactorIntensity = Vec4 1.0 0.72 0.22 1.8
            , mdgSurfaceParams0 = Vec4 0.09 5.5 1.4 0.0
            }
        ]
      camPos = Vec3 0.0 5.8 (-18.5)
      view = lookAtLh v3Zero (v3Sub (Vec3 0.0 2.8 10.0) camPos) (Vec3 0.0 1.0 0.0)
      proj = perspectiveLhReverseZVk (wf / hf) 54.0 0.2 160.0
      vp = mat4Mul proj view
  invVp <- maybe (TIO.putStrLn "VP not invertible" >> exitFailure) pure (mat4Inverse vp)

  let mkInst idx pos yaw sl matIdx =
        let rel = v3Sub pos camPos
            m = transformToWorldMatrix (Transform rel (Vec3 0 yaw 0) (Vec3 1 1 1))
         in ( InstanceDataGpu
                { idgCameraRelativeModel = m
                , idgPrevCameraRelativeModel = m
                , idgBoundsCenterRadius = Vec4 rel.v3x rel.v3y rel.v3z 10.0
                , idgMeshMaterialSkin = (matIdx, 0, 0, castFloatToWord32 1.0)
                , idgDrawCmdTemplate = (sl.masIndexCount, sl.masFirstIndex, fromIntegral sl.masVertexOffset, idx)
                }
            , TranslucentDrawRef sl idx
            )
      sceneItems =
        [ mkInst 0 (Vec3 0.0 (-1.3) 6.0) 0.0 sBasin 0
        , mkInst 1 (Vec3 0.0 3.8 17.5) 0.0 sCliff 1
        , mkInst 2 (Vec3 (-9.5) 0.0 8.0) 0.2 sPillar 1
        , mkInst 3 (Vec3 9.5 0.0 8.0) (-0.2) sPillar 1
        , mkInst 4 (Vec3 (-12.5) 0.0 19.0) 0.0 sPillar 0
        , mkInst 5 (Vec3 12.5 0.0 19.0) 0.0 sPillar 0
        , mkInst 6 (Vec3 0.0 0.2 5.5) 0.0 sWater 2
        , mkInst 7 (Vec3 0.0 4.1 14.3) 0.0 sWaterfall 3
        , mkInst 8 (Vec3 (-4.8) 0.25 3.5) 0.0 sAura 4
        ]
      insts = map fst sceneItems
      refs = map snd sceneItems
      opaqueDraws = take 6 refs
      waterDraws = take 2 (drop 6 refs)
      fxDraws = drop 8 refs
      mkFrame atmo t =
        GlobalFrameUniform
          { gfuViewProjCamRel = vp
          , gfuPrevViewProjCamRel = vp
          , gfuViewCamRel = view
          , gfuSunDirIntensity =
              Vec4 atmo.apSunDir.v3x atmo.apSunDir.v3y atmo.apSunDir.v3z atmo.apSunIntensity
          , gfuCameraWorldPosTime = Vec4 camPos.v3x camPos.v3y camPos.v3z t
          , gfuJitterCurrPrev = Vec4 0 0 0 0
          , gfuWindDirStrength = Vec4 0.8 1.2 0.6 0.3
          , gfuScreenSizeInv = Vec4 wf hf (1.0 / wf) (1.0 / hf)
          }
      fogOn = defaultFroxelFog
      fogOff = defaultFroxelFog {ffcEnabled = False}
      ocean = defaultOceanWater
      day = atmosphereDay
      twi = atmosphereTwilight
      night = atmosphereNight
      runEnv atmo fog =
        executeEnvironmentScene
          pass
          (mkFrame atmo 2.4)
          insts
          mats
          opaqueDraws
          waterDraws
          fxDraws
          invVp
          atmo
          fog
          ocean
          2.4

  (dayRep, dayRgba, extras) <- runEnv day fogOn True
  (_, dayRepRgba, _) <- runEnv day fogOn False
  (_, nightNoFogRgba, _) <- runEnv night fogOff False
  (_, twiRgba, _) <- runEnv twi fogOn False
  (nightRep, nightRgba, _) <- runEnv night fogOn False

  BS.writeFile (outDir </> "env_day.png") (encodeRgba8Png w h dayRgba)
  BS.writeFile (outDir </> "env_twilight.png") (encodeRgba8Png w h twiRgba)
  BS.writeFile (outDir </> "env_night.png") (encodeRgba8Png w h nightRgba)
  mapM_ (\(name, bytes) -> BS.writeFile (outDir </> T.unpack name) bytes) extras

  let repeatSsim = computeSsimRgba w h dayRgba dayRepRgba
      dayTwiSsim = computeSsimRgba w h dayRgba twiRgba
      dayNightSsim = computeSsimRgba w h dayRgba nightRgba
      fogSsim = computeSsimRgba w h nightRgba nightNoFogRgba

  destroyEnvironmentScenePass pass
  destroyVkContext ctx

  let shadersOk =
        s7d.p7dShadersCompiled == 11
          && s7d.p7dMaxPushConstantBytes <= 64
          && s7d.p7dDeferredAtmoReady
      rgOk = length rgPasses == 4
      repeatOk = repeatSsim >= 0.9999
      twiOk = dayTwiSsim < 0.95
      nightOk = dayNightSsim < 0.90
      fogOk = fogSsim < 0.99
      vvlOk = nightRep.eprVvlErrors == 0 && nightRep.eprVvlWarnings == 0
      allOk = shadersOk && rgOk && repeatOk && twiOk && nightOk && fogOk && vvlOk
      payload =
        object
          [ "phase" .= ("7-D" :: Text)
          , "ok" .= allOk
          , "shader_suite" .= s7d
          , "render_graph_passes" .= rgPasses
          , "day_report" .= dayRep
          , "repeat_golden_ssim" .= repeatSsim
          , "day_vs_twilight_ssim" .= dayTwiSsim
          , "day_vs_night_ssim" .= dayNightSsim
          , "fog_delta_ssim" .= fogSsim
          , "vvl_errors" .= nightRep.eprVvlErrors
          , "vvl_warnings" .= nightRep.eprVvlWarnings
          , "checks"
              .= object
                [ "shaders_ok" .= shadersOk
                , "render_graph_ok" .= rgOk
                , "repeat_ok" .= repeatOk
                , "twilight_ok" .= twiOk
                , "night_ok" .= nightOk
                , "fog_ok" .= fogOk
                , "vvl_ok" .= vvlOk
                ]
          ]
      reportPath = outDir </> "phase7d_report.json"
  BL.writeFile reportPath (encodePretty payload)
  BL8.putStrLn (encodePretty payload)
  unless allOk $ do
    TIO.putStrLn ("phase7d-verify FAILED -> " <> T.pack reportPath)
    exitFailure
