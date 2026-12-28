-- | Live Vulkan verification command for `Phase 7-B` (`ubx-cli phase7b-verify`).
-- Verifies 14-shader G-Buffer + Hi-Z suite, 1,024-instance GPU-Driven Indirect Draw
-- (`vkCmdDrawIndexedIndirectCount`), Global `Set 0` Bindless + `MaterialData` SSBO,
-- 4-MRT G-Buffer + non-zero `SceneVelocity`, and `DynamicSurfaceStampFeature` gate.
module Phase7bCmd
  ( runPhase7bVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Maybe (fromMaybe)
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
  , mat4Mul
  , perspectiveLhReverseZVk
  , transformToWorldMatrix
  , v3Sub
  , v3Zero
  )
import Ubx.Render
import Ubx.Runtime

buildCheckerRgba ::
  Int -> Int -> (Word8, Word8, Word8, Word8) -> (Word8, Word8, Word8, Word8) -> ByteString
buildCheckerRgba size cell (r0, g0, b0, a0) (r1, g1, b1, a1) =
  BS.pack
    [ c
    | y <- [0 .. size - 1]
    , x <- [0 .. size - 1]
    , let pick = even ((x `div` cell) + (y `div` cell))
          (r, g, b, a) = if pick then (r0, g0, b0, a0) else (r1, g1, b1, a1)
    , c <- [r, g, b, a]
    ]

extractFrustumPlanes :: Mat4 -> (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
extractFrustumPlanes (Mat4 c0 c1 c2 c3) =
  let row0 = Vec4 c0.v4x c1.v4x c2.v4x c3.v4x
      row1 = Vec4 c0.v4y c1.v4y c2.v4y c3.v4y
      row2 = Vec4 c0.v4z c1.v4z c2.v4z c3.v4z
      row3 = Vec4 c0.v4w c1.v4w c2.v4w c3.v4w
      addV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax + bx) (ay + by) (az + bz) (aw + bw)
      subV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax - bx) (ay - by) (az - bz) (aw - bw)
      normP (Vec4 x y z w) =
        let l = max 1.0e-6 (sqrt (x * x + y * y + z * z))
         in Vec4 (x / l) (y / l) (z / l) (w / l)
   in ( normP (addV row3 row0)
      , normP (subV row3 row0)
      , normP (addV row3 row1)
      , normP (subV row3 row1)
      , normP row2
      , normP (subV row3 row2)
      )

runPhase7bVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase7bVerify root outDir mSpirv = do
  createDirectoryIfMissing True outDir
  (suiteReport, bins) <-
    loadPhase7bShaderSuite mSpirv root
      >>= either (\e -> TIO.putStrLn ("PHASE 7-B SHADER FAIL: " <> e) >> exitFailure) pure
  (vfs, _) <-
    openProjectVfs root >>= either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure
  ctx <-
    createVkContext (RendererConfig "ubx-phase7b-verify" 640 360 True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure

  let w = 640 :: Word32
      h = 360 :: Word32
      totalInst = 1024 :: Int
  pass <- createGBufferIndirectPass ctx w h (totalInst + 4) 16 bins

  mHero <- loadMeshViaVfs vfs "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
  mBoss <- loadMeshViaVfs vfs "assets/meshes/dino_lancer_v/kaiju_bargas.gltf"
  let mCube = proceduralUnitCube
  s0 <- appendGBufferMesh pass mCube
  s1 <- appendGBufferMesh pass mHero
  s2 <- appendGBufferMesh pass mBoss
  let slices = [s0, s1, s2]

  texA <-
    registerGBufferTexture pass 64 64 (buildCheckerRgba 64 8 (210, 185, 145, 255) (105, 88, 70, 255))
  texB <-
    registerGBufferTexture pass 64 64 (buildCheckerRgba 64 8 (90, 165, 110, 255) (45, 95, 58, 255))
  texC <-
    registerGBufferTexture pass 64 64 (buildCheckerRgba 64 8 (120, 150, 225, 255) (55, 78, 130, 255))

  let mats =
        [ defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.95 0.75 0.28 1.0
            , mdgPbrShading = Vec4 0.28 0.85 1.0 shadingDefaultLit
            , mdgTextures0 = (texA, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.42 0.76 0.45 1.0
            , mdgPbrShading = Vec4 0.78 0.0 1.0 shadingFoliage
            , mdgTextures0 = (texB, 1, 2, 0)
            , mdgSurfaceParams0 = Vec4 0.2 0.0 0.25 0.0
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.85 0.42 0.36 1.0
            , mdgPbrShading = Vec4 0.55 0.10 1.0 shadingDefaultLit
            , mdgTextures0 = (texA, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.92 0.72 0.62 1.0
            , mdgPbrShading = Vec4 0.48 0.0 1.0 shadingSubsurfaceFace
            , mdgTextures0 = (0, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.35 0.55 0.95 1.0
            , mdgPbrShading = Vec4 0.35 0.65 1.0 shadingStylizedToon
            , mdgTextures0 = (texC, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 1.0 0.55 0.12 1.0
            , mdgEmissiveFactorIntensity = Vec4 1.0 0.45 0.10 2.5
            , mdgPbrShading = Vec4 0.5 0.0 1.0 shadingUnlit
            , mdgTextures0 = (0, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.68 0.64 0.60 1.0
            , mdgPbrShading = Vec4 0.88 0.05 1.0 shadingDefaultLit
            , mdgTextures0 = (texA, 1, 2, 0)
            }
        , defaultMaterialDataGpu
            { mdgBaseColorFactor = Vec4 0.24 0.88 0.76 1.0
            , mdgPbrShading = Vec4 0.32 0.45 1.0 shadingDefaultLit
            , mdgTextures0 = (texC, 1, 2, 0)
            }
        ]

  let camPos = Vec3 0.0 9.5 (-18.0)
      view = lookAtLh v3Zero (v3Sub (Vec3 0.0 0.5 10.0) camPos) (Vec3 0.0 1.0 0.0)
      proj = perspectiveLhReverseZVk (fromIntegral w / fromIntegral h) 55.0 0.2 180.0
      vp = mat4Mul proj view
      planes = extractFrustumPlanes vp
      frame =
        GlobalFrameUniform
          { gfuViewProjCamRel = vp
          , gfuPrevViewProjCamRel = vp
          , gfuViewCamRel = view
          , gfuSunDirIntensity = Vec4 0.45 0.78 0.42 1.2
          , gfuCameraWorldPosTime = Vec4 camPos.v3x camPos.v3y camPos.v3z 2.35
          , gfuJitterCurrPrev = Vec4 0.0 0.0 0.0 0.0
          , gfuWindDirStrength = Vec4 0.85 1.4 0.52 0.22
          , gfuScreenSizeInv =
              Vec4 (fromIntegral w) (fromIntegral h) (1.0 / fromIntegral w) (1.0 / fromIntegral h)
          }
      oneBits = castFloatToWord32 1.0
      mkInst i =
        let row = i `div` 32
            col = i `mod` 32
            x = (fromIntegral col - 15.5) * 2.1 :: Float
            z =
              if row >= 28
                then (-25.0) - fromIntegral (row - 28) * 4.0
                else (fromIntegral row - 3.0) * 2.3
            y = sin (fromIntegral col * 0.35) * cos (fromIntegral row * 0.31) * 0.6
            yaw = fromIntegral i * 0.23
            dx = if i `mod` 4 == 0 then 0.55 else 0.0
            dyaw = if i `mod` 4 == 0 then 0.14 else 0.0
            curM =
              transformToWorldMatrix (Transform (v3Sub (Vec3 x y z) camPos) (Vec3 0.0 yaw 0.0) (Vec3 1.0 1.0 1.0))
            prvM =
              transformToWorldMatrix
                (Transform (v3Sub (Vec3 (x - dx) y z) camPos) (Vec3 0.0 (yaw - dyaw) 0.0) (Vec3 1.0 1.0 1.0))
            slice = slices !! (i `mod` length slices)
            matIdx = fromIntegral (i `mod` length mats) :: Word32
            bc = v3Sub (Vec3 x (y + 0.5) z) camPos
         in InstanceDataGpu
              { idgCameraRelativeModel = curM
              , idgPrevCameraRelativeModel = prvM
              , idgBoundsCenterRadius = Vec4 bc.v3x bc.v3y bc.v3z 1.45
              , idgMeshMaterialSkin = (matIdx, 0, 0, oneBits)
              , idgDrawCmdTemplate =
                  ( slice.masIndexCount
                  , slice.masFirstIndex
                  , fromIntegral slice.masVertexOffset
                  , fromIntegral i
                  )
              }
      inst1024 = map mkInst [0 .. totalInst - 1]
      folPos = v3Sub (Vec3 0.0 0.2 (-3.5)) camPos
      folM = transformToWorldMatrix (Transform folPos v3Zero (Vec3 1.2 1.8 1.2))
      folInst =
        InstanceDataGpu
          { idgCameraRelativeModel = folM
          , idgPrevCameraRelativeModel = folM
          , idgBoundsCenterRadius = Vec4 folPos.v3x (folPos.v3y + 1.0) folPos.v3z 2.0
          , idgMeshMaterialSkin = (1, 0, 0, oneBits)
          , idgDrawCmdTemplate = (s1.masIndexCount, s1.masFirstIndex, fromIntegral s1.masVertexOffset, 777)
          }
      instWithFol = inst1024 <> [folInst]

  (rep1024, _aovs1) <- executeGBufferAndCaptureAovs pass frame inst1024 mats planes 0.2 1 Nothing
  (repFol, aovsFol) <-
    executeGBufferAndCaptureAovs
      pass
      frame
      instWithFol
      mats
      planes
      0.2
      2
      (Just (s1, fromIntegral totalInst))
  mapM_ (\(name, bytes) -> BS.writeFile (outDir </> T.unpack name) bytes) aovsFol

  let lookupAov k = fromMaybe BS.empty (lookup k aovsFol)
      albB = lookupAov "gbuf_albedo.png"
      matB = lookupAov "gbuf_material.png"
      nrmB = lookupAov "gbuf_normal.png"
      mrtDistinct = albB /= matB && albB /= nrmB && matB /= nrmB && not (BS.null albB)

  -- DynamicSurfaceStampFeature clean-vs-dirty gate
  let st0 = newDynamicSurfaceStamp 256
      st1 =
        markStampDirty
          (DynamicSurfaceStampRequest "arena_floor" (0.5, 0.5) 0.12 (0.85, 0.25, 0.1, 1.0) 0.3)
          st0
      (cleared, st2) = clearStampDirty st1
      stampGateOk =
        not (isStampFeatureEnabled st0)
          && isStampFeatureEnabled st1
          && cleared == 1
          && not (isStampFeatureEnabled st2)

  destroyGBufferIndirectPass pass
  destroyVkContext ctx

  let shadersOk = suiteReport.p7bShadersCompiled == 14 && suiteReport.p7bMaxPushConstantBytes <= 112
      cullOk = rep1024.gfrVisibleInstances > 0 && rep1024.gfrVisibleInstances < rep1024.gfrTotalInstances
      indirectOk = rep1024.gfrIndirectDrawCalls == 1 && rep1024.gfrUsedIndirectCount
      velocityOk = repFol.gfrNonZeroVelocityPixels > 0
      vvlOk = repFol.gfrVvlErrors == 0 && repFol.gfrVvlWarnings == 0
      allOk = shadersOk && cullOk && indirectOk && velocityOk && mrtDistinct && stampGateOk && vvlOk
      payload =
        object
          [ "phase" .= ("7-B" :: Text)
          , "ok" .= allOk
          , "shader_suite" .= suiteReport
          , "indirect_1024" .= rep1024
          , "with_foliage_wind" .= repFol
          , "mrt_distinct" .= mrtDistinct
          , "dynamic_surface_stamp_gate_ok" .= stampGateOk
          , "vvl_errors" .= repFol.gfrVvlErrors
          , "vvl_warnings" .= repFol.gfrVvlWarnings
          , "checks"
              .= object
                [ "shaders_ok" .= shadersOk
                , "cull_ok" .= cullOk
                , "indirect_ok" .= indirectOk
                , "velocity_ok" .= velocityOk
                , "mrt_distinct" .= mrtDistinct
                , "stamp_gate_ok" .= stampGateOk
                , "vvl_ok" .= vvlOk
                ]
          ]
      reportPath = outDir </> "phase7b_report.json"
  BL.writeFile reportPath (encodePretty payload)
  BL8.putStrLn (encodePretty payload)
  unless allOk $ do
    TIO.putStrLn ("phase7b-verify FAILED -> " <> T.pack reportPath)
    exitFailure
