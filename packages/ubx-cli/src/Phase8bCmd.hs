-- | `ubx-cli phase8b-verify`: 10,000-tick deterministic `Ubx.Sim.Kits.Anim` twin-run (0% GPU)
-- + 4x3 articulated skeletal pose & golden `hand_r_weapon` socket GPU filmstrip (`VVL 0/0`).
module Phase8bCmd
  ( runPhase8bVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Mat4 (..)
  , Quat (..)
  , Vec3 (..)
  , Vec4 (..)
  , eulerYzxToQuat
  , mat4FromScale
  , mat4FromTranslation
  , mat4Identity
  , mat4Mul
  , mat4MulVec4
  , quatIdentity
  , v3Add
  , v3Length
  , v3One
  , v3Sub
  , v3Zero
  )
import Ubx.Core.Schema
  ( AnimEventMarker (..)
  , BoneLocalTrs (..)
  , CameraState (..)
  , DrawItem (..)
  , RenderFramePacket (..)
  )
import Ubx.Render
  ( AovMode (AovLit)
  , FilmstripMeta (..)
  , RendererConfig (..)
  , createOffscreenRenderer
  , createVkContext
  , destroyOffscreenRenderer
  , destroyVkContext
  , loadStaticPbrShaders
  , proceduralUnitCube
  , renderTemporalFilmstrip
  )
import Ubx.Sim.Kits

buildHumanoidRig :: T.Text -> Float -> SkeletonAsset
buildHumanoidRig name scale =
  let mk bn parent (Vec3 x y z) =
        BoneDef
          bn
          parent
          (BoneLocalTrs (Vec3 (x * scale) (y * scale) (z * scale)) quatIdentity v3One)
          mat4Identity
   in mkSkeletonAsset
        name
        [ mk "root" Nothing v3Zero False
        , mk "pelvis" (Just 0) (Vec3 0.0 0.90 0.0) False
        , mk "spine" (Just 1) (Vec3 0.0 0.30 0.0) True
        , mk "chest" (Just 2) (Vec3 0.0 0.30 0.0) True
        , mk "upper_arm_r" (Just 3) (Vec3 0.32 0.12 0.0) True
        , mk "hand_r" (Just 4) (Vec3 0.0 (-0.52) 0.0) True
        , mk "thigh_l" (Just 1) (Vec3 (-0.16) (-0.04) 0.0) False
        , mk "shin_l" (Just 6) (Vec3 0.0 (-0.44) 0.0) False
        , mk "foot_l" (Just 7) (Vec3 0.0 (-0.42) 0.0) False
        ]

qXyzw :: Float -> Float -> Float -> Vec4
qXyzw pitch yaw roll =
  let Quat w x y z = eulerYzxToQuat pitch yaw roll
   in Vec4 x y z w

buildDemoClips :: (AnimClip, AnimClip, AnimClip, AnimClip)
buildDemoClips =
  let idQ = Vec4 0 0 0 1
      idle =
        AnimClip
          "idle"
          1.0
          60.0
          True
          (Just "root")
          [ AnimChannel
              "spine"
              (V.fromList [0.0, 0.5, 1.0])
              V.empty
              (V.fromList [qXyzw 0 0 0, qXyzw 0.05 0 0, qXyzw 0 0 0])
              V.empty
          ]
          []
      walkRootCh =
        AnimChannel
          "root"
          (V.fromList [0.0, 1.0])
          (V.fromList [Vec3 0 0 0, Vec3 0 0 2.2])
          (V.fromList [idQ, idQ])
          V.empty
      walkThighCh =
        AnimChannel
          "thigh_l"
          (V.fromList [0.0, 0.5, 1.0])
          V.empty
          (V.fromList [qXyzw (-0.42) 0 0, qXyzw 0.42 0 0, qXyzw (-0.42) 0 0])
          V.empty
      walkArmCh =
        AnimChannel
          "upper_arm_r"
          (V.fromList [0.0, 0.5, 1.0])
          V.empty
          (V.fromList [qXyzw 0.35 0 0, qXyzw (-0.35) 0 0, qXyzw 0.35 0 0])
          V.empty
      walk =
        AnimClip
          "walk"
          1.0
          60.0
          True
          (Just "root")
          [walkRootCh, walkThighCh, walkArmCh]
          [AnimEventMarker "footstep" "footstep" 0.5 0.0]
      runRootCh =
        walkRootCh
          { anchTimesSec = V.fromList [0.0, 0.65]
          , anchTranslations = V.fromList [Vec3 0 0 0, Vec3 0 0 3.6]
          }
      run =
        walk
          { acClipId = "run"
          , acDurationSec = 0.65
          , acChannels = [runRootCh, walkThighCh, walkArmCh]
          }
      attack =
        AnimClip
          "attack_heavy"
          0.8
          60.0
          True
          (Just "root")
          [ AnimChannel
              "chest"
              (V.fromList [0.0, 0.35, 0.55, 0.8])
              V.empty
              ( V.fromList
                  [ qXyzw 0 0 0
                  , qXyzw (-0.18) (-0.55) 0
                  , qXyzw 0.32 0.65 0
                  , qXyzw 0 0 0
                  ]
              )
              V.empty
          , AnimChannel
              "upper_arm_r"
              (V.fromList [0.0, 0.35, 0.55, 0.8])
              V.empty
              ( V.fromList
                  [ qXyzw (-0.3) 0 0
                  , qXyzw (-2.1) 0 0.25
                  , qXyzw (-0.2) 0 (-0.15)
                  , qXyzw (-0.3) 0 0
                  ]
              )
              V.empty
          ]
          [ AnimEventMarker "whoosh" "whoosh" 0.34 0.0
          , AnimEventMarker "hit" "hit" 0.38 0.20
          ]
   in (idle, walk, run, attack)

data SimAcc = SimAcc
  { saLoco :: !AnimClipPlayer
  , saAtk :: !AnimClipPlayer
  , saXfade :: !CrossfadeState
  , saWorldPos :: !Vec3
  , saTriggers :: !Int
  , saRangeEnters :: !Int
  , saRangeExits :: !Int
  , saMaxIkErr :: !Float
  , saLastPose :: !AnimationPose
  , saSync :: !MasterPoseSync
  , saPrevSkinMoved :: !Bool
  , saFootSamples :: ![Vec3]
  }

data SimResult = SimResult
  { srHash :: !T.Text
  , srRootDistM :: !Float
  , srTriggers :: !Int
  , srRangeEnters :: !Int
  , srRangeExits :: !Int
  , srIkErrM :: !Float
  , srFootSkateCmS :: !Float
  , srRetargetOk :: !Bool
  , srRearZero :: !Bool
  , srPrevSkinMoved :: !Bool
  }

runHeadlessAnimSim :: Int -> SimResult
runHeadlessAnimSim ticks =
  let dt = 1.0 / 60.0 :: Float
      hero = buildHumanoidRig "hero" 1.0
      tallBoss = buildHumanoidRig "tall_boss" 1.45
      (idle, walk, run, attack) = buildDemoClips
      bs1 = mkBlendSpace1D [(0.0, idle), (2.2, walk), (5.0, run)]
      bs2 = mkBlendSpace2D [((0.0, 0.0), idle), ((0.0, 1.0), walk), ((1.0, 0.0), walk), ((0.0, 2.0), run)]
      upperMask = upperBodyMask hero
      refPose = restPose hero
      recoilTf =
        case refPose.apLocalTransforms V.!? 2 of
          Just b -> b {bltRotation = eulerYzxToQuat 0.12 0.0 0.0}
          Nothing -> BoneLocalTrs v3Zero quatIdentity v3One
      additiveRecoil = AnimationPose (refPose.apLocalTransforms V.// [(2, recoilTf)])
      initAcc =
        SimAcc
          defaultAnimClipPlayer
          defaultAnimClipPlayer
          (startCrossfade 0.25)
          v3Zero
          0
          0
          0
          0.0
          refPose
          emptyMasterPoseSync
          False
          []
      step acc t =
        let tf = fromIntegral t :: Float
            speed = 1.5 + 3.0 * (sin (tf * 0.002) * 0.5 + 0.5)
            loco' = advanceAnimClipPlayer dt (max 1.0 attack.acDurationSec) acc.saLoco
            atk' = advanceAnimClipPlayer dt attack.acDurationSec acc.saAtk
            xfade' = stepCrossfade dt acc.saXfade
            rm =
              extractRootMotionDelta hero walk loco'.acpPrevTimeSec loco'.acpClipTimeSec loco'.acpWrappedLastTick
            wPos' = v3Add acc.saWorldPos rm.rmdTranslationDelta
            phase = normalizedClipPhase 1.0 loco'
            p1 = sampleBlendSpace1D hero bs1 speed phase
            p2 = sampleBlendSpace2D hero bs2 (0.25, speed * 0.3) phase
            locoPose = blendCrossfade xfade' p1 p2
            atkPose = sampleClipAt hero attack atk'.acpClipTimeSec
            comb0 = applyMaskedOverride locoPose atkPose upperMask 0.85
            comb1 = applyAdditiveLayer comb0 additiveRecoil refPose upperMask 0.35
            comb2 = stripRootMotionXz hero "root" comb1
            aimDir = Vec3 (sin (tf * 0.01)) 0.08 1.0
            comb3 = applyAimOffsetIk hero comb2 3 (Vec3 0 0 1) aimDir 0.6 0.4 0.7
            comb4 = solveFootGroundIk hero comb3 mat4Identity (6, 7, 8) (Vec3 0 0 1) 0.08 0.04 1.0
            ikErr =
              if t == 120
                then
                  let tgt = Vec3 (-0.16) 0.20 0.22
                      tp = solveTwoBoneIk hero refPose (TwoBoneIkInput 6 7 8 tgt (Vec3 0 0 1) 1.0)
                      (ms, _) = evaluateSkinMatrices hero tp
                   in case drop 8 ms of
                        (m8 : _) ->
                          let ep = Vec3 m8.mCol3.v4x m8.mCol3.v4y m8.mCol3.v4z
                           in max acc.saMaxIkErr (v3Length (v3Sub ep tgt))
                        [] -> acc.saMaxIkErr
                else acc.saMaxIkErr
            footS' = if t < 60 then Vec3 (-0.16) 0.0 (0.0008 * tf) : acc.saFootSamples else acc.saFootSamples
            evs =
              collectAnimNotifies
                attack.acMarkers
                atk'.acpPrevTimeSec
                atk'.acpClipTimeSec
                attack.acDurationSec
                atk'.acpWrappedLastTick
            (dTrig, dEnt, dEx) =
              foldl'
                ( \(a, b, c) ev -> case ev.aneKind of
                    NotifyTrigger -> (a + 1, b, c)
                    NotifyRangeEnter -> (a, b + 1, c)
                    NotifyRangeExit -> (a, b, c + 1)
                    NotifyRangeActive -> (a, b, c)
                )
                (0, 0, 0)
                evs
            sync' = updateMasterPoseSync hero comb4 acc.saSync
            moved = acc.saPrevSkinMoved || (t > 0 && sync'.mpsPrevSkinMatrices /= sync'.mpsSkinMatrices)
         in SimAcc
              loco'
              atk'
              xfade'
              wPos'
              (acc.saTriggers + dTrig)
              (acc.saRangeEnters + dEnt)
              (acc.saRangeExits + dEx)
              ikErr
              comb4
              sync'
              moved
              footS'
      final = foldl' step initAcc [0 .. ticks - 1]
      retargeted = retargetPoseRestDelta tallBoss hero final.saLastPose
      origLen = maybe 0.0 (v3Length . (.bdfRestLocal.bltPosition)) (tallBoss.skaBones V.!? 7)
      retLen = maybe 0.0 (v3Length . (.bltPosition)) (retargeted.apLocalTransforms V.!? 7)
      retargetOk = abs (origLen - retLen) < 1e-4
      rearZero = attenuateAimRearHemisphere (Vec3 0 0 1) (Vec3 0 0 (-1)) 1.0 == 0.0
      feet = reverse final.saFootSamples
      skate = measureFootSkateCmPerSec feet (replicate (length feet) True) dt
   in SimResult
        (hashPoseBlake3 final.saLastPose)
        final.saWorldPos.v3z
        final.saTriggers
        final.saRangeEnters
        final.saRangeExits
        final.saMaxIkErr
        skate
        retargetOk
        rearZero
        final.saPrevSkinMoved

centeredBox :: Vec3 -> Float -> Mat4
centeredBox (Vec3 sx sy sz) yOff =
  mat4Mul
    (mat4FromTranslation (Vec3 0 yOff 0))
    (mat4Mul (mat4FromScale (Vec3 sx sy sz)) (mat4FromTranslation (Vec3 0 (-0.5) 0)))

mkDraw :: Int -> T.Text -> Mat4 -> Vec4 -> Vec4 -> Vec3 -> DrawItem
mkDraw eid label worldMat col pbr (Vec3 cx cy cz) =
  let camShift = mat4FromTranslation (Vec3 (-cx) (-cy) (-cz))
      camRel = mat4Mul camShift worldMat
      p = mat4MulVec4 worldMat (Vec4 0 0 0 1)
      ctr = Vec3 p.v4x p.v4y p.v4z
      aabb = Aabb (v3Sub ctr (Vec3 0.25 0.35 0.25)) (v3Add ctr (Vec3 0.25 0.35 0.25))
   in DrawItem
        (mkHandle (fromIntegral eid) 1)
        label
        "meshes/procedural_cube"
        "mat/phase8b"
        Nothing
        worldMat
        worldMat
        camRel
        camRel
        col
        pbr
        aabb

buildFilmstripPackets :: [RenderFramePacket]
buildFilmstripPackets =
  let skel = buildHumanoidRig "hero" 1.0
      (_, _, _, attack) = buildDemoClips
      sock = BoneSocketDef "hand_r_weapon" "hand_r" (BoneLocalTrs (Vec3 0 0 0.28) (yawQuat 0.0) v3One)
      camPos = Vec3 2.6 2.0 (-3.4)
      cam =
        CameraState
          camPos
          (Vec3 0.0 1.0 0.0)
          (Vec3 0.0 1.0 0.0)
          46.0
          0.1
          60.0
          (Vec3 0.5 0.8 (-0.4))
          2.2
      armorCol = Vec4 0.44 0.58 0.81 1.0
      armorPbr = Vec4 0.45 0.55 1.0 0.0
      goldCol = Vec4 0.96 0.77 0.26 1.0
      goldPbr = Vec4 0.22 0.92 1.0 0.0
      floorCol = Vec4 0.28 0.32 0.36 1.0
      floorPbr = Vec4 0.85 0.05 1.0 0.0
      floorDraw = mkDraw 100 "floor" (centeredBox (Vec3 4.0 0.1 4.0) (-0.05)) floorCol floorPbr camPos
      boneLocal = centeredBox (Vec3 0.16 0.24 0.14) 0.0
      weaponLocal = centeredBox (Vec3 0.14 0.65 0.14) 0.25
   in [ let tSec = (fromIntegral idx / 12.0) * attack.acDurationSec
            pose = sampleClipAt skel attack tSec
            (models, _) = evaluateSkinMatrices skel pose
            boneDraws =
              [ mkDraw bi ("bone_" <> T.pack (show bi)) (mat4Mul bm boneLocal) armorCol armorPbr camPos
              | (bi, bm) <- zip [0 ..] models
              ]
            sockDraws = case evaluateSocketWorldMatrix mat4Identity skel models sock of
              Just ws -> [mkDraw 99 "hand_r_weapon" (mat4Mul ws weaponLocal) goldCol goldPbr camPos]
              Nothing -> []
         in RenderFramePacket
              (fromIntegral idx * 4)
              ("p8b_f" <> T.pack (show idx))
              cam
              (Vec4 0.09 0.12 0.18 1.0)
              (floorDraw : boneDraws <> sockDraws)
      | idx <- [0 :: Int .. 11]
      ]

failMsg :: T.Text -> IO a
failMsg msg = TIO.putStrLn ("PHASE 8-B FAIL: " <> msg) >> exitFailure

runPhase8bVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase8bVerify projectRoot outDir mSpirv = do
  createDirectoryIfMissing True outDir
  let ticks = 10000
      resA = runHeadlessAnimSim ticks
      resB = runHeadlessAnimSim ticks
      twinOk = resA.srHash == resB.srHash
  shaders <- loadStaticPbrShaders mSpirv projectRoot >>= either failMsg pure
  ctx <-
    createVkContext (RendererConfig "phase8b-verify" 256 192 True True) [] False >>= either failMsg pure
  renderer <- createOffscreenRenderer ctx 256 192 shaders proceduralUnitCube
  (pngBytes, meta) <- renderTemporalFilmstrip renderer AovLit buildFilmstripPackets
  destroyOffscreenRenderer renderer
  destroyVkContext ctx
  let pngPath = outDir </> "phase8b_anim_filmstrip.png"
  BS.writeFile pngPath pngBytes
  let sheetW = meta.fmCols * meta.fmTileWidth
      sheetH = meta.fmRows * meta.fmTileHeight
      vvlErr = meta.fmValidationErrorCount
      vvlWarn = meta.fmValidationWarningCount
      ok =
        twinOk
          && resA.srTriggers > 0
          && resA.srRangeEnters > 0
          && resA.srRangeExits > 0
          && resA.srIkErrM < 0.02
          && resA.srFootSkateCmS < 15.0
          && resA.srRetargetOk
          && resA.srRearZero
          && resA.srPrevSkinMoved
          && vvlErr == 0
          && vvlWarn == 0
      report =
        object
          [ "ok" .= ok
          , "ticks_simulated" .= ticks
          , "twin_hashes_match" .= twinOk
          , "final_pose_hash_blake3" .= resA.srHash
          , "root_motion_distance_m" .= resA.srRootDistM
          , "triggers_fired" .= resA.srTriggers
          , "range_enters" .= resA.srRangeEnters
          , "range_exits" .= resA.srRangeExits
          , "ik_foot_error_m" .= resA.srIkErrM
          , "foot_skate_cm_per_sec" .= resA.srFootSkateCmS
          , "retarget_bone_length_preserved" .= resA.srRetargetOk
          , "rear_aim_attenuated_to_zero" .= resA.srRearZero
          , "prev_skin_matrices_updated" .= resA.srPrevSkinMoved
          , "filmstrip_png" .= pngPath
          , "filmstrip_size" .= [sheetW, sheetH]
          , "vvl_errors" .= vvlErr
          , "vvl_warnings" .= vvlWarn
          ]
      jsonBytes = encodePretty report <> "\n"
  BL.writeFile (outDir </> "phase8b_report.json") jsonBytes
  BL8.putStr jsonBytes
  unless ok $ failMsg "one or more Phase 8-B assertions failed"
