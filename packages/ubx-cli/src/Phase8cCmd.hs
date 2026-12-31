-- | `ubx-cli phase8c-verify`: 512-volume 8-bin SAH `CollisionBvh`, `KinematicCharacterMotor`
-- obstacle course, 3D weapon-socket swept `HitQuery` + 1-tick `replay-debug` diff,
-- angular-constrained PBD ragdoll in isolated `CosmeticRagdollWorld`, and `DebugWire` overlay PNG.
module Phase8cCmd
  ( runPhase8cVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Word (Word32, Word64)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Ids (blake3Hex, mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4FromTranslation
  , mat4Identity
  , mat4Mul
  , quatIdentity
  , quatToMat4
  , v3Add
  , v3Length
  , v3One
  , v3Sub
  , v3Zero
  )
import Ubx.Core.Schema (BoneLocalTrs (..), DebugPrimitive (..), HeightField)
import Ubx.Render
  ( FullGfxOutput (FullGfxHeadless)
  , RendererConfig (..)
  , ShowcaseDirectorState (..)
  , ShowcaseFrameInputs (..)
  , ShowcaseInput (..)
  , ValidationCounters (..)
  , buildDebugWireSegments
  , createFullGraphicsRuntime
  , destroyFullGraphicsRuntime
  , emptyShowcaseInput
  , initialShowcaseState
  , loadUltraShaderBundle
  , readFullGfxValidationCounters
  , readbackFullGfxPng
  , renderFullGfxFrame
  , resetFullGfxTemporalHistory
  , stepShowcaseDirector
  )
import Ubx.Render.UltraOptions (UltraRenderOptions (..), stoneAgeUltraDefaults)
import Ubx.Sim.Kits
import Ubx.Sim.World (defaultSimConfig, emptySimWorld, worldStateHash)

buildCourse :: (HeightField, SahBvh, [Aabb])
buildCourse =
  let hf =
        mkHeightFieldFromFn
          33
          33
          0.5
          ( \x _ ->
              if x > 4.0
                then (x - 4.0) * 2.2
                else
                  if x < -2.0
                    then (-2.0 - x) * 0.36
                    else 0.0
          )
          (\_ _ -> False)
      stairBoxes =
        [ Aabb (Vec3 (-1.5) 0.0 z0) (Vec3 1.5 top (z0 + 0.95))
        | i <- [0 :: Int .. 3]
        , let top = fromIntegral (i + 1) * 0.30
              z0 = 0.8 + fromIntegral i * 0.9
        ]
      wallBox = Aabb (Vec3 (-12.0) 0.0 4.6) (Vec3 12.0 3.0 5.2)
      allBoxes = stairBoxes <> [wallBox]
      vols =
        [ CollisionVolume (mkHandle (fromIntegral (10 + i)) 1) b layerDefault
        | (i, b) <- zip [0 :: Int ..] allBoxes
        ]
   in (hf, buildSahBvh vols, allBoxes)

data CourseRes = CourseRes
  { crHash :: !T.Text
  , crPath :: ![Vec3]
  , crFalls :: !Int
  , crTunnels :: !Int
  , crSteps :: !Int
  , crSlides :: !Int
  , crSlopes :: !Int
  , crSeps :: !Int
  }

runMotorCourse :: HeightField -> SahBvh -> CourseRes
runMotorCourse hf bvh =
  let m0 = (mkKinematicMotor (Vec3 0.0 0.0 (-0.5)) defaultKinematicMotorConfig) {kcmGrounded = True}
      step (m, revPath, falls, tunnels, steps, slides, slopes, acc) t =
        let mImp = if t == 160 then applyMotorImpulse (Vec3 3.5 0.0 0.5) m else m
            moveXz = if t < 240 then (0.2, 1.0) else (1.0, 0.0)
            (rep, m') =
              stepKinematicMotor
                LocoGround
                (KinematicMotorInput moveXz (t == 180) v3Zero)
                hf
                bvh
                (1.0 / 60.0)
                mImp
            Vec3 px py pz = m'.kcmPosition
            falls' = falls + if py < -0.2 then 1 else 0
            tunnels' = tunnels + if pz > 4.62 then 1 else 0
            steps' = steps + if rep.kmsrSteppedUp then 1 else 0
            slides' = slides + if rep.kmsrWallSlid then 1 else 0
            slopes' = slopes + if rep.kmsrSlopeRejected then 1 else 0
            path' = if t `mod` 6 == 0 then m'.kcmPosition : revPath else revPath
            acc' = acc <> T.pack (show (px, py, pz)) <> ";"
         in (m', path', falls', tunnels', steps', slides', slopes', acc')
      (mEnd, revPathF, fallsF, tunnelsF, stepsF, slidesF, slopesF, hashInput) =
        foldl' step (m0, [], 0, 0, 0, 0, 0, T.empty) [0 :: Int .. 359]
      (seps, _) =
        separateActorCapsules
          [ (mkHandle 1 1, mEnd.kcmPosition, 0.45)
          , (mkHandle 2 1, v3Add mEnd.kcmPosition (Vec3 0.25 0.0 0.0), 0.45)
          ]
      h = blake3Hex (TE.encodeUtf8 hashInput)
   in CourseRes h (reverse revPathF) fallsF tunnelsF stepsF slidesF slopesF seps

buildRagdollRig :: SkeletonAsset
buildRagdollRig =
  let mk nm p pos = BoneDef nm p (BoneLocalTrs pos quatIdentity v3One) mat4Identity
   in mkSkeletonAsset
        "ragdoll_rig"
        [ mk "pelvis" Nothing (Vec3 0.0 1.0 0.0) False
        , mk "chest" (Just 0) (Vec3 0.0 0.42 0.0) True
        , mk "head" (Just 1) (Vec3 0.0 0.34 0.0) True
        , mk "upper_arm_r" (Just 1) (Vec3 0.28 0.08 0.0) True
        , mk "thigh_l" (Just 0) (Vec3 (-0.14) (-0.06) 0.0) False
        , mk "hand_r" (Just 3) (Vec3 0.0 (-0.45) 0.0) True
        ]

runSweepTest :: SkeletonAsset -> Float -> (Int, [Vec3], Vec3, [(Word64, T.Text)])
runSweepTest skel perturbEnemyZ =
  let sock = BoneSocketDef "hand_r_weapon" "hand_r" (BoneLocalTrs (Vec3 0 0 0.2) quatIdentity v3One)
      attacker = mkHandle 1 1
      enemy = mkHandle 2 1
      hurtboxes =
        [ BoneCapsuleHitbox
            enemy
            "chest"
            (Vec3 0.0 0.7 (1.2 + perturbEnemyZ))
            (Vec3 0.0 1.5 (1.2 + perturbEnemyZ))
            0.32
        ]
      (models, _) = evaluateSkinMatrices skel (restPose skel)
      step (flt, mPrev, totalHits, revArc, lastPt, revTl) t =
        let yaw = -1.2 + (fromIntegral t / 47.0) * 2.4
            owner = mat4Mul (mat4FromTranslation v3Zero) (quatToMat4 (yawQuat yaw))
            ws = fromMaybe mat4Identity (evaluateSocketWorldMatrix owner skel models sock)
            cap = weaponCapsuleFromSocketMatrix ws v3Zero (Vec3 0.0 0.0 1.1) 0.16
            (hs, flt') = case mPrev of
              Nothing -> ([], flt)
              Just prevC -> sweepWeaponCapsule prevC cap hurtboxes attacker 6 flt
            total' = totalHits + length hs
            hitPt' = case hs of
              (h : _) -> h.hqrHitPoint
              [] -> lastPt
            tlEntry = (fromIntegral t, "hits=" <> T.pack (show total'))
         in (flt', Just cap, total', cap.c3dEnd : revArc, hitPt', tlEntry : revTl)
      (_, _, hitsF, revArcF, hitPtF, revTlF) =
        foldl' step (emptyHitFilterSet, Nothing, 0, [], Vec3 0.0 1.1 1.2, []) [0 :: Int .. 47]
   in (hitsF, reverse revArcF, hitPtF, reverse revTlF)

polylinePrims :: Vec4 -> [Vec3] -> [DebugPrimitive]
polylinePrims col pts =
  [ DebugLine p0 p1 col
  | (p0, p1) <- zip pts (drop 1 pts)
  ]

renderDebugOverlay ::
  FilePath ->
  FilePath ->
  Maybe FilePath ->
  [Aabb] ->
  [Vec3] ->
  [Vec3] ->
  Vec3 ->
  [Vec3] ->
  IO ValidationCounters
renderDebugOverlay projectRoot outPng mSpirv courseBoxes path arc hitPt ragdollPts = do
  (_, bundle) <- loadUltraShaderBundle mSpirv projectRoot >>= either failMsg pure
  let dw = 640 :: Word32
      dh = 360 :: Word32
      opts =
        stoneAgeUltraDefaults
          { uroRenderScale = 1.0
          , uroShowHud = True
          , uroShowDebugWire = True
          }
      camState =
        initialShowcaseState
          { sdsCameraPos = Vec3 6.8 4.6 (-5.2)
          , sdsCameraYaw = -0.76
          , sdsCameraPitch = -0.37
          , sdsOptions = opts
          }
      pathLifted = [Vec3 x (y + 0.15) z | Vec3 x y z <- path]
      ragOff = [Vec3 (x + 2.0) y z | Vec3 x y z <- ragdollPts]
      prims =
        [DebugAabb b (Vec4 0.28 0.95 0.45 0.95) | b <- courseBoxes]
          <> polylinePrims (Vec4 0.25 0.95 1.0 1.0) pathLifted
          <> polylinePrims (Vec4 1.0 0.85 0.18 1.0) arc
          <> [DebugSphere hitPt 0.35 (Vec4 1.0 0.25 0.2 1.0)]
          <> polylinePrims (Vec4 0.95 0.32 1.0 1.0) ragOff
      wireSegs = buildDebugWireSegments prims camState.sdsCameraPos Nothing
      hudLines =
        [ "Phase 8-C · SAH BVH / Motor / HitQuery / PBD"
        , "Wire: green=course cyan=path gold=arc red=hit magenta=ragdoll"
        ]
  rt <-
    createFullGraphicsRuntime
      (RendererConfig "ubx-phase8c-verify" dw dh True True)
      projectRoot
      1.0
      bundle
      >>= either failMsg pure
  resetFullGfxTemporalHistory rt
  let (_, fi0) =
        stepShowcaseDirector
          (1.0 / 60.0)
          dw
          dh
          (emptyShowcaseInput {siUpdateOptions = Just (const opts)})
          camState
      fi = fi0 {sfiWireSegments = wireSegs, sfiHudLines = hudLines}
  _ <- renderFullGfxFrame rt fi FullGfxHeadless
  readbackFullGfxPng rt outPng
  vc <- readFullGfxValidationCounters rt
  destroyFullGraphicsRuntime rt
  pure vc

failMsg :: T.Text -> IO a
failMsg msg = TIO.putStrLn ("PHASE 8-C FAIL: " <> msg) >> exitFailure

runPhase8cVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase8cVerify projectRoot outDir mSpirv = do
  createDirectoryIfMissing True outDir

  -- 1. 512-volume 8-bin 3-axis SAH BVH vs linear raycast.
  let insOne b i =
        let x = fromIntegral (i `mod` 16) * 3.0
            z = fromIntegral (i `div` 16) * 3.0
         in insertSahVolume
              (mkHandle (fromIntegral i) 1)
              (Aabb (Vec3 x 0 z) (Vec3 (x + 1) 2 (z + 1)))
              layerDefault
              b
      dirty = foldl' insOne emptySahBvh [0 :: Int .. 511]
      built = rebuildSahBvh dirty
      ro = Vec3 (-2.0) 1.0 24.5
      rd = Vec3 1.0 0.0 0.0
      (linHit, linVis) = sahRaycastWithStats ro rd 100.0 layerDefault dirty
      (sahHit, sahVis) = sahRaycastWithStats ro rd 100.0 layerDefault built
      sahMatch = linHit == sahHit
      sahNodes = sahNodeCount built

  -- 2. Kinematic obstacle course twin-run BLAKE3.
  let (hf, courseBvh, courseBoxes) = buildCourse
      resA = runMotorCourse hf courseBvh
      resB = runMotorCourse hf courseBvh
      motorTwinOk = resA.crHash == resB.crHash

  -- 3. 3D weapon-socket capsule sweep + 1-tick replay-debug diff.
  let skel = buildRagdollRig
      (hits, arc, hitPt, tlBase) = runSweepTest skel 0.0
      (missHits, _, _, tlMiss) = runSweepTest skel 2.5
      perturbedDiff = hits /= missHits
      expectedTick = case [t | ((t, h0), (_, h1)) <- zip tlBase tlMiss, h0 /= h1] of
        (t : _) -> t
        [] -> 0
      replayRep = isolateBugTick expectedTick tlBase tlMiss
      replayIsolated = replayRep.rdrBugIsolatedExactTick

  -- 4. 120-tick angular-constrained PBD ragdoll isolated in CosmeticRagdollWorld.
  let simW0 = emptySimWorld defaultSimConfig
      simHashBefore = worldStateHash simW0
      corpse = mkHandle 99 1
      rw0 =
        spawnJointedRagdoll
          corpse
          skel
          (restPose skel)
          mat4Identity
          (Vec3 3.0 1.0 1.5)
          defaultHumanoidRagdollProfile
          (setCosmeticHeightField (mkFlatHeightField 17 17 1.0 0.0) emptyCosmeticRagdollWorld)
      rwF = iterate (stepCosmeticRagdollWorld (1.0 / 60.0)) rw0 !! 120
      pts = ragdollPositions corpse rwF
      minY = foldl' (\a p -> min a p.v3y) (1.0 / 0.0) pts
      maxSpan = foldl' (\acc a -> foldl' (\acc2 b -> max acc2 (v3Length (v3Sub a b))) acc pts) 0.0 pts
      cosmeticIsolated = worldStateHash simW0 == simHashBefore

  -- 5. DebugWire collision overlay screenshot (VVL 0/0).
  let pngPath = outDir </> "phase8c_collision_overlay.png"
  vc <- renderDebugOverlay projectRoot pngPath mSpirv courseBoxes resA.crPath arc hitPt pts

  let ok =
        sahMatch
          && sahNodes > 64
          && sahVis < 96
          && motorTwinOk
          && resA.crFalls == 0
          && resA.crTunnels == 0
          && resA.crSteps >= 3
          && resA.crSlides > 0
          && resA.crSlopes > 0
          && resA.crSeps >= 1
          && hits == 1
          && perturbedDiff
          && replayIsolated
          && length pts == 5
          && minY > -0.5
          && maxSpan < 2.5
          && cosmeticIsolated
          && vc.vcErrors == 0
          && vc.vcWarnings == 0
      report =
        object
          [ "ok" .= ok
          , "sah_volumes" .= (512 :: Int)
          , "sah_nodes" .= sahNodes
          , "sah_nodes_visited" .= sahVis
          , "linear_nodes_visited" .= linVis
          , "sah_matches_bruteforce" .= sahMatch
          , "motor_ticks" .= (360 :: Int)
          , "motor_twin_hashes_match" .= motorTwinOk
          , "floor_falls" .= resA.crFalls
          , "wall_tunnelings" .= resA.crTunnels
          , "stepped_up_count" .= resA.crSteps
          , "wall_slide_count" .= resA.crSlides
          , "slope_rejected_count" .= resA.crSlopes
          , "actor_separations" .= resA.crSeps
          , "sweep_hits_registered" .= hits
          , "perturbed_tick_diverged" .= perturbedDiff
          , "replay_debug_isolated" .= replayIsolated
          , "ragdoll_bones" .= length pts
          , "ragdoll_min_y" .= minY
          , "ragdoll_max_span_m" .= maxSpan
          , "cosmetic_isolated" .= cosmeticIsolated
          , "overlay_png" .= pngPath
          , "vvl_errors" .= vc.vcErrors
          , "vvl_warnings" .= vc.vcWarnings
          ]
      jsonBytes = encodePretty report <> "\n"
  BL.writeFile (outDir </> "phase8c_report.json") jsonBytes
  BL8.putStr jsonBytes
  unless ok $ failMsg "one or more Phase 8-C assertions failed"
