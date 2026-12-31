module Main (main) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector qualified as V
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
import Ubx.Core.Schema (AnimEventMarker (..), BoneLocalTrs (..))
import Ubx.Sim.Kits
import Ubx.Sim.World (ActorMeta (..), defaultSimConfig, emptySimWorld, spawnActor, worldStateHash)

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-sim-kits"
      [ testCase "CollisionBvh raycast hits closest box & WorldCellStreamer unlocks floor" $ do
          let e1 = mkHandle 1 1
              e2 = mkHandle 1 2
              bvh =
                buildCollisionBvh
                  [ BvhEntry e1 (Aabb (Vec3 (-1) 0 4) (Vec3 1 2 6)) False
                  , BvhEntry e2 (Aabb (Vec3 (-1) 0 10) (Vec3 1 2 12)) False
                  ]
          fmap fst (bvhRaycast (Vec3 0 1 0) (Vec3 0 0 1) 20 bvh) @?= Just e1
          let st0 = WorldCellStreamer 16 Set.empty True 0
              st1 = updateCellStreamer (Vec3 2 0 2) st0
              st2 = updateCellStreamer (Vec3 3 0 3) st1
          st1.wcsFloorSafetyLocked @?= True
          st2.wcsFloorSafetyLocked @?= False
      , testCase "Physics swept-sphere CCD, 60-tick rewind ringbuffer, and 12-iter PBD ragdoll" $ do
          assertBool
            "CCD hit"
            (sweptSphereHitsAabb (Vec3 0 1 0) (Vec3 0 1 5) 0.5 (Aabb (Vec3 (-1) 0 2) (Vec3 1 2 3)))
          let e = mkHandle 1 1
              cap = Capsule (Vec3 0 0 0) (Vec3 0 2 0) 0.5
              rb = pushRewindFrame 10 [(e, cap)] emptyRewindBuffer
          queryRewindHit 10 cap rb @?= [e]
          let nodes0 = [RagdollNode (Vec3 0 2 0) (Vec3 0 2 0) 0 False, RagdollNode (Vec3 1 2 0) (Vec3 1 2 0) 1 False]
              nodes1 = stepPbdRagdoll12 (1 / 60) [RagdollConstraint 0 1 1.0] nodes0
          length nodes1 @?= 2
      , testCase "Navigation A* finds path and detects NAV_ISLAND_DETECTED" $ do
          let g = NavGrid 5 5 (Set.fromList [(1, 0), (1, 1), (1, 2), (1, 3), (1, 4)])
          assertBool "island detected" (detectNavIsland g (0, 0) (4, 4))
          let gOpen = NavGrid 5 5 Set.empty
          case aStarGrid gOpen (0, 0) (2, 2) of
            NavPath pts -> assertBool "path non-empty" (length pts >= 5)
            NavIslandDetected e -> assertFailure (show e)
      , testCase "CameraCutInputHold eliminates direction-flip spikes across sudden cuts" $ do
          let feel = evaluateLocomotionAcrossCuts 12
          feel.lfmCutDeviationSpikes @?= 0
          feel.lfmPass @?= True
      , testCase "AgentAi parallel vs sequential produces bit-identical BLAKE3 hashes" $ do
          let meta =
                ActorMeta
                  "npc"
                  "soldier"
                  "assets/meshes/engine/unit_cube.gltf"
                  "assets/material_instances/engine/default_lit.matinst"
                  Nothing
                  (Vec4 0.5 0.5 0.5 1)
                  (Vec4 0.5 0.5 1 0)
                  (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
              w0 =
                foldl
                  (\w i -> snd (spawnActor meta (Transform (Vec3 (fromIntegral i) 0 0) v3Zero v3One) w))
                  (emptySimWorld defaultSimConfig)
                  [0 .. 49 :: Int]
              wSeq = runParallelNpcSim False 50 w0
              wPar = runParallelNpcSim True 50 w0
          worldStateHash wPar @?= worldStateHash wSeq
      , testCase "ReplayDebug isolates exact divergence tick & FunProxy passes" $ do
          let base = [(t, "h" <> if t == 70 then "A" else "0") | t <- [0 .. 100]]
              bad = [(t, "h" <> if t >= 70 then "B" else "0") | t <- [0 .. 100]]
              rep = isolateBugTick 70 base bad
          rep.rdrBugIsolatedExactTick @?= True
          rep.rdrDetectedTick @?= Just 70
          let fp = buildFunProxyReport [PersonaResult PersonaRusher 1.8 241 [0.2, 0.6, 0.9]] 8.0 8
          fp.fprOverallPass @?= True
      , testCase "UiCore 2-pass layout, ClipMask, gamepad focus, hitTest & queryUiTree" $ do
          let vp = UiRect 0 0 640 360
              btnA = UiNode "a" "A" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 6 Nothing True False []
              btnB = UiNode "b" "B" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 6 Nothing True False []
              root =
                UiNode
                  "r"
                  "Root"
                  SizeFill
                  SizeFill
                  10
                  10
                  DirRow
                  14
                  (Just (NineSliceSpec 8 8 8 8))
                  False
                  True
                  [btnA, btnB]
              t0 = UiTree root (Just "a")
              t1 = moveUiFocus vp FocusRight t0
              q = queryUiTree vp t1
          t1.utFocusedId @?= Just "b"
          q.uqnClipCornerRadius @?= 14
          q.uqnHasNineSlice @?= True
          hitTestUi vp 20 20 t1 @?= Just "a"
          hitTestUi vp 150 20 t1 @?= Just "b"
      , testCase "Anim sampler, wrap root motion, notifies, 2-bone IK, retarget & MasterPoseSync" $ do
          let mkB nm p pos =
                BoneDef nm p (BoneLocalTrs pos quatIdentity v3One) mat4Identity
              skel =
                mkSkeletonAsset
                  "rig"
                  [ mkB "root" Nothing v3Zero False
                  , mkB "spine" (Just 0) (Vec3 0 0.9 0) True
                  , mkB "arm_r" (Just 1) (Vec3 0.3 0.4 0) True
                  , mkB "thigh_l" (Just 0) (Vec3 (-0.15) 0.85 0) False
                  , mkB "shin_l" (Just 3) (Vec3 0 (-0.45) 0) False
                  , mkB "foot_l" (Just 4) (Vec3 0 (-0.40) 0) False
                  ]
              boss =
                mkSkeletonAsset
                  "boss"
                  [ mkB "root" Nothing v3Zero False
                  , mkB "spine" (Just 0) (Vec3 0 1.3 0) True
                  , mkB "arm_r" (Just 1) (Vec3 0.45 0.6 0) True
                  , mkB "thigh_l" (Just 0) (Vec3 (-0.22) 1.25 0) False
                  , mkB "shin_l" (Just 3) (Vec3 0 (-0.65) 0) False
                  , mkB "foot_l" (Just 4) (Vec3 0 (-0.60) 0) False
                  ]
              walk =
                AnimClip
                  "walk"
                  1.0
                  60.0
                  True
                  (Just "root")
                  [ AnimChannel
                      "root"
                      (V.fromList [0.0, 1.0])
                      (V.fromList [Vec3 0 0 0, Vec3 0 0 2.0])
                      (V.fromList [Vec4 0 0 0 1, Vec4 0 0 0 1])
                      (V.fromList [Vec3 1 1 1, Vec3 1 1 1])
                  ]
                  [ AnimEventMarker "step" "step" 0.5 0.0
                  , AnimEventMarker "hit" "hit" 0.2 0.3
                  ]
              pMid = sampleClipAt skel walk 0.5
              zMid = maybe 0.0 (.bltPosition.v3z) (pMid.apLocalTransforms V.!? 0)
          assertBool "sample midpoint z ~ 1.0" (abs (zMid - 1.0) < 1e-4)
          let rm = extractRootMotionDelta skel walk 0.9 0.1 True
          assertBool "wrap root motion z ~ 0.4" (abs (rm.rmdTranslationDelta.v3z - 0.4) < 1e-3)
          let evEnter = collectAnimNotifies walk.acMarkers 0.15 0.25 1.0 False
              evTrig = collectAnimNotifies walk.acMarkers 0.45 0.55 1.0 False
          assertBool "range enter" (any (\e -> e.aneKind == NotifyRangeEnter) evEnter)
          assertBool "trigger" (any (\e -> e.aneKind == NotifyTrigger) evTrig)
          assertBool "range exit" (any (\e -> e.aneKind == NotifyRangeExit) evTrig)
          let target = Vec3 (-0.15) 0.25 0.25
              ikPose = solveTwoBoneIk skel (restPose skel) (TwoBoneIkInput 3 4 5 target (Vec3 0 0 1) 1.0)
              (models, _) = evaluateSkinMatrices skel ikPose
          case drop 5 models of
            (mEnd : _) ->
              let solved = Vec3 mEnd.mCol3.v4x mEnd.mCol3.v4y mEnd.mCol3.v4z
               in assertBool "2-bone IK err < 0.015" (v3Length (v3Sub solved target) < 0.015)
            [] -> assertFailure "missing foot matrix"
          assertBool "rear aim == 0" (attenuateAimRearHemisphere (Vec3 0 0 1) (Vec3 0 0 (-1)) 1.0 == 0.0)
          let skate = measureFootSkateCmPerSec [Vec3 0 0 0, Vec3 0 0 0.001] [True, True] (1.0 / 60.0)
          assertBool "foot skate < 10 cm/s" (skate < 10.0)
          let ret = retargetPoseRestDelta boss skel pMid
              origLen = maybe 0.0 (v3Length . (.bdfRestLocal.bltPosition)) (boss.skaBones V.!? 4)
              retLen = maybe 0.0 (v3Length . (.bltPosition)) (ret.apLocalTransforms V.!? 4)
          assertBool "retarget preserves bone length" (abs (origLen - retLen) < 1e-4)
          let sync0 = updateMasterPoseSync skel (restPose skel) emptyMasterPoseSync
              sync1 = updateMasterPoseSync skel pMid sync0
          assertBool
            "MasterPoseSync tracks prev skin matrices"
            ( sync1.mpsPrevSkinMatrices == sync0.mpsSkinMatrices
                && sync1.mpsSkinMatrices /= sync1.mpsPrevSkinMatrices
            )
      , testCase "SahBvh 512 volumes matches linear raycast and prunes nodes" $ do
          let mkVol i =
                let x = fromIntegral (i `mod` 16) * 3.0
                    z = fromIntegral (i `div` 16) * 3.0
                 in CollisionVolume
                      (mkHandle (fromIntegral i) 1)
                      (Aabb (Vec3 x 0 z) (Vec3 (x + 1) 2 (z + 1)))
                      layerDefault
              dirty =
                foldl'
                  (\b i -> let v = mkVol i in insertSahVolume v.cvEntity v.cvAabb v.cvLayerMask b)
                  emptySahBvh
                  [0 .. 511 :: Int]
              built = rebuildSahBvh dirty
              ro = Vec3 (-2) 1 24.5
              rd = Vec3 1 0 0
              (linHit, linVis) = sahRaycastWithStats ro rd 100 layerDefault dirty
              (sahHit, sahVis) = sahRaycastWithStats ro rd 100 layerDefault built
          sahHit @?= linHit
          assertBool "SAH nodes > 64" (sahNodeCount built > 64)
          assertBool "SAH prunes > 5x" (sahVis < 96 && sahVis < linVis `div` 5)
          let cc =
                CompoundCollider
                  [ (identityTransform, CShapeBox (Vec3 1 2 1))
                  , (Transform (Vec3 3 0 0) v3Zero v3One, CShapeSphere 0.5)
                  ]
              cb = compoundWorldAabb identityTransform cc
          assertBool "compound world AABB spans both shapes" (cb.aabbMax.v3x >= 3.5 && cb.aabbMin.v3x <= -1.0)
      , testCase "KinematicCharacterMotor climbs stair, rejects cliff, slides wall & separates actors" $ do
          let hf =
                mkHeightFieldFromFn
                  33
                  33
                  0.5
                  (\x _ -> if x > 4.0 then (x - 4.0) * 2.2 else 0.0)
                  (\_ _ -> False)
              bvh =
                buildSahBvh
                  [ CollisionVolume (mkHandle 1 1) (Aabb (Vec3 (-2) 0 1) (Vec3 2 0.30 2)) layerDefault
                  , CollisionVolume (mkHandle 2 1) (Aabb (Vec3 (-12) 0 3) (Vec3 12 3 3.5)) layerDefault
                  ]
              stepLoop (m, st, sl) _ =
                let (rep, m') = stepKinematicMotor LocoGround (KinematicMotorInput (0.3, 1.0) False v3Zero) hf bvh (1 / 60) m
                 in (m', st || rep.kmsrSteppedUp, sl || rep.kmsrWallSlid)
              (mEnd, stepped, slid) =
                foldl' stepLoop (mkKinematicMotor v3Zero defaultKinematicMotorConfig, False, False) [1 .. 90 :: Int]
          assertBool "stepped up 0.30m stair" stepped
          assertBool "slid along wall" slid
          assertBool "no wall tunnel" (mEnd.kcmPosition.v3z < 3.0)
          let (_, cliffRej) =
                foldl'
                  ( \(m, rej) _ ->
                      let (rep, m') = stepKinematicMotor LocoGround (KinematicMotorInput (1.0, 0.0) False v3Zero) hf bvh (1 / 60) m
                       in (m', rej || rep.kmsrSlopeRejected)
                  )
                  (mkKinematicMotor (Vec3 3.6 0 0) defaultKinematicMotorConfig, False)
                  [1 .. 60 :: Int]
          assertBool "rejected 65 deg cliff" cliffRej
          let (seps, sepActors) = separateActorCapsules [(mkHandle 1 1, Vec3 0 0 0, 0.5), (mkHandle 2 1, Vec3 0.4 0 0, 0.5)]
          seps @?= 1
          case sepActors of
            [(_, p0, _), (_, p1, _)] -> assertBool "actors separated" (abs (p1.v3x - p0.v3x) >= 0.99)
            _ -> assertFailure "expected 2 actors"
      , testCase "sweepWeaponCapsule hits once and CosmeticRagdollWorld stays isolated" $ do
          let attacker = mkHandle 1 1
              enemy = mkHandle 2 1
              hurt = [BoneCapsuleHitbox enemy "chest" (Vec3 0 0.8 1.5) (Vec3 0 1.6 1.5) 0.3]
              prevC = Capsule3d (Vec3 (-1.2) 1.2 1.4) (Vec3 (-1.2) 1.2 2.0) 0.15
              currC = Capsule3d (Vec3 1.2 1.2 1.4) (Vec3 1.2 1.2 2.0) 0.15
              (hs1, flt1) = sweepWeaponCapsule prevC currC hurt attacker 8 emptyHitFilterSet
              (hs2, _) = sweepWeaponCapsule prevC currC hurt attacker 8 flt1
          length hs1 @?= 1
          length hs2 @?= 0
          let simW0 = emptySimWorld defaultSimConfig
              hBefore = worldStateHash simW0
              skel =
                mkSkeletonAsset
                  "rd"
                  [ BoneDef "pelvis" Nothing (BoneLocalTrs (Vec3 0 1 0) quatIdentity v3One) mat4Identity False
                  , BoneDef "chest" (Just 0) (BoneLocalTrs (Vec3 0 0.42 0) quatIdentity v3One) mat4Identity True
                  , BoneDef "head" (Just 1) (BoneLocalTrs (Vec3 0 0.34 0) quatIdentity v3One) mat4Identity True
                  , BoneDef
                      "upper_arm_r"
                      (Just 1)
                      (BoneLocalTrs (Vec3 0.28 0.08 0) quatIdentity v3One)
                      mat4Identity
                      True
                  , BoneDef
                      "thigh_l"
                      (Just 0)
                      (BoneLocalTrs (Vec3 (-0.14) (-0.06) 0) quatIdentity v3One)
                      mat4Identity
                      False
                  ]
              rw0 =
                spawnJointedRagdoll
                  enemy
                  skel
                  (restPose skel)
                  mat4Identity
                  (Vec3 3 1 1.5)
                  defaultHumanoidRagdollProfile
                  emptyCosmeticRagdollWorld
              rwF = iterate (stepCosmeticRagdollWorld (1 / 60)) rw0 !! 120
              pts = ragdollPositions enemy rwF
              minY = foldl' (\a p -> min a p.v3y) (1 / 0) pts
          assertBool "ragdoll has 5 bones" (length pts == 5)
          assertBool "ragdoll stays above floor" (minY >= 0.0)
          worldStateHash simW0 @?= hBefore
      , testCase
          "Phase 9-A ActionTimeline, StatModifier, OrbitCameraRig, TacticalFsm, NavAgent, SpawnDirector, AgentAi"
          $ do
            let slash = ActionTimelineDef "slash" 4 4 8 [ActionCancelWindow 6 12 ["dodge"]] 10.0 0
                dodge = ActionTimelineDef "dodge" 2 6 4 [] 12.0 0
                defs = Map.fromList [("slash", slash), ("dodge", dodge)]
                (_, tl0) = tryStartOrCancelAction slash 0 emptyActionTimelineState
                buf0 = pushBufferedInput "dodge" 2 10 defaultInputBufferQueue
                (earlyRes, buf1, tl1) = consumeBufferedAction defs 2 buf0 tl0
                tl6 = iterate (snd . stepActionTimelineTick) tl1 !! 6
                (lateRes, _, tlFinal) = consumeBufferedAction defs 6 buf1 tl6
            earlyRes @?= Nothing
            lateRes @?= Just "dodge"
            tlFinal.atsCancelCount @?= 1
            let st0 =
                  addStatModifier (StatModifier "buff" "damage" ModMul 0.25 (Just 2))
                    $ addStatModifier (StatModifier "flat" "damage" ModAdd 20.0 Nothing)
                    $ setStatBase "damage" 100.0 emptyStatModifierStack
            assertBool "stat initial ~ 150" (abs (evaluateStat "damage" st0 - 150.0) < 1e-4)
            let st2 = stepStatModifierTick (stepStatModifierTick st0)
            activeModifierCount st2 @?= 1
            assertBool "stat after expiry ~ 120" (abs (evaluateStat "damage" st2 - 120.0) < 1e-4)
            let camBvh =
                  buildSahBvh
                    [CollisionVolume (mkHandle 1 1) (Aabb (Vec3 (-3) 0 (-3)) (Vec3 3 4 (-2))) layerCameraCollision]
                rig0 =
                  addCameraTrauma
                    0.8
                    (setCameraLock CamHardLock (Just (Vec3 0 1.2 8)) (mkOrbitCameraRig defaultOrbitCameraRigConfig))
                (camOut, rig1, _) = stepOrbitCameraRig (Vec3 0 1.5 0) (0, 0) camBvh (mkRng 42) (1 / 60) rig0
            assertBool "camera clamped" camOut.ocroCollisionClamped
            assertBool "camera shook" (abs camOut.ocroRollRad > 0.0)
            assertBool "trauma decayed" (rig1.ocrsTrauma < 0.8)
            let trk = foldl' (\t _ -> observePlayPattern "heavy_attack" t) emptyPlayPatternTracker [1 .. 8 :: Int]
                (tacSt, tacIntent, _, _) =
                  decideTacticalFsm
                    defaultSkirmisherProfile
                    (TacticalObservation 2.5 0.9 0.9 True 1)
                    (Just trk)
                    (mkRng 7)
                    defaultTacticalFsm
            tacSt @?= TacStrafe
            tacIntent @?= "counter_habit_evade"
            let nav = bakeNavGridFromHeightField (mkFlatHeightField 17 17 1.0 0.0) 45.0
                (okNav, ag0) = setNavDestination nav (Vec3 6 0 6) (mkNavAgent (Vec3 (-6) 0 (-6)) defaultNavAgentConfig)
            assertBool "nav path found" okNav
            assertBool "LOS smoothed <= 3 wps" (length ag0.nasWaypoints <= 3)
            let frozen = ag0.nasPosition
                agStuck =
                  foldl'
                    ( \a _ -> snd (stepNavAgentSteer [] Nothing nav (1 / 60) (a {nasPosition = frozen, nasLastPos = frozen}))
                    )
                    ag0
                    [1 .. 20 :: Int]
            assertBool "stuck recovery triggered" (agStuck.nasRecoveryCount >= 1)
            let dir = mkWeightedSpawnDirector defaultSkirmishSpawnPool
                (wa, _) = spawnWeightedWave dir 0.1 Map.empty (mkRng 99)
                (wb, _) = spawnWeightedWave dir 0.1 Map.empty (mkRng 99)
            wa @?= wb
            assertBool "threat gate blocks champion" ("champion" `notElem` wa)
            let dna =
                  mergeAgentDna
                    defaultAgentDna
                    (AgentDnaPatch Nothing (Just 0.9) Nothing Nothing Nothing Nothing Nothing Nothing)
                g0 =
                  reinforceAction
                    DriveBond
                    "greet"
                    0.1
                    False
                    (reinforceAction DriveSafety "flee" 0.6 True emptyNeuralMemoryGraph)
                (pruned, g1) = sleepPrune 0.3 g0
                (_, sm1, _) =
                  finishEpisode
                    (InteroceptiveSnapshot 0.9 0.2 0.1 0.8)
                    0.5
                    (beginEpisode "rest" DriveRest (InteroceptiveSnapshot 0.8 0.6 0.4 0.7) 0.4 emptySelfMonitor)
                    g1
                (vol, _) =
                  evaluateVolition (VolitionRequest 1 emptyAffectVector dna 0.9 0.9 0.1 False 0.0) emptyRecentRefusal
                (rChoice, _) =
                  selectRhythmAction
                    [("rest", UtilityFactors 1 1 1 1 1)]
                    emptyAffectVector
                    g1
                    (1 / 60)
                    defaultActionRhythm
                tone =
                  chooseNextStoryletTone
                    0.9
                    False
                    ( triggerStoryletBeat
                        (StoryletBeat "b1" ToneCrisis False Set.empty False)
                        (triggerStoryletBeat (StoryletBeat "b2" ToneCrisis False Set.empty False) emptyStoryletDirector)
                    )
                (shown, _) = tryShowBubble BubbleInviteExclaim 1.0 defaultSomaticExpressive
            assertBool "sleep pruned weak non-LTP" (pruned >= 1 && Map.size g1.nmgActionEdges == 1)
            sm1.smEpisodesEvaluated @?= 1
            assertBool "volition accepted warmly" (isVolitionAccepted vol.veOutcome)
            assertBool "rhythm picked rest" (fmap fst rChoice == Just "rest")
            assertBool "director avoids 3rd consecutive crisis" (tone /= ToneCrisis)
            assertBool "bubble shown once" shown
      , testCase "L10n EN/KO catalog, fallback safety, CJK wrap & UiCore pointer hover/click" $ do
          let catKo = defaultL10nCatalog
              catEn = setL10nLocale LocaleEn catKo
          lookupL10n catKo "ui.play" @?= "게임 시작"
          lookupL10n catEn "ui.play" @?= "Play"
          lookupL10n catEn "ui.nonexistent" @?= "ui.nonexistent"
          let wrappedKo = wrapTextLines 4 "다이노랜서출격"
              wrappedEn = wrapTextLines 8 "hello world ok"
          assertBool "Korean wraps char-by-char" (length wrappedKo == 2 && wrappedKo == ["다이노랜", "서출격"])
          assertBool "English wraps on words" (wrappedEn == ["hello", "world ok"])
          let vp = UiRect 0 0 320 120
              root0 =
                UiNode
                  "root"
                  "root"
                  SizeFill
                  SizeFill
                  8
                  8
                  DirRow
                  4
                  Nothing
                  True
                  False
                  [ UiNode "play_btn" "l10n:ui.play" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 4 Nothing True False []
                  , UiNode "quit_btn" "l10n:ui.quit" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 4 Nothing True False []
                  ]
              tree0 = applyL10nToUiTree catKo Map.empty (UiTree root0 Nothing)
          case tree0.utRoot.unChildren of
            (b0 : _) -> b0.unLabel @?= "게임 시작"
            [] -> assertFailure "expected child button"
          let (hov, ps1) = pointerMoveUi vp 20 20 tree0 emptyUiPointerState
              (dwn, ps2) = pointerDownUi vp 20 20 tree0 ps1
              (act, tree1, _) = pointerUpUi vp 20 20 tree0 ps2
          hov @?= Just "play_btn"
          dwn @?= Just "play_btn"
          act @?= PointerClicked "play_btn"
          tree1.utFocusedId @?= Just "play_btn"
      , testCase "ScenarioPlayer v2 Catmull-Rom, hard cut, cues, handover & ep01 alias compatibility" $ do
          let raw =
                "{\"schema_version\":2,\"scenario_id\":\"intro\",\"fps\":60.0,\"duration_sec\":1.0,\"control_mode_locks\":[{\"start_sec\":0.0,\"end_sec\":0.99,\"mode\":\"cinematic_locked\",\"block_player_input\":true}],\"camera_track\":[{\"time_sec\":0.0,\"pos\":[0,2,-10],\"target\":[0,1,0],\"fov_deg\":55},{\"time_sec\":0.5,\"position\":[3,3,-6],\"target\":[0,1.5,0],\"fov_deg\":45},{\"time_sec\":0.8,\"position\":[-4,2,-4],\"target\":[0,1.2,0],\"is_cut\":true},{\"time_sec\":1.0,\"position\":[-2,2,-5],\"target\":[0,1.2,0]}],\"actor_tracks\":[{\"actor_id\":\"hero\",\"keys\":[{\"time_sec\":0.0,\"position\":[0,0,-2],\"yaw_rad\":0.0,\"anim_clip\":\"idle\"},{\"time_sec\":1.0,\"position\":[0,0,2],\"yaw_rad\":1.5,\"anim_clip\":\"walk\"}]}],\"cues\":[{\"time_sec\":0.25,\"name\":\"roar\"},{\"time_sec\":0.75,\"kind\":\"fx\",\"ref\":\"pyro\"}]}" ::
                  BS.ByteString
          case parseScenarioJson raw of
            Left err -> assertFailure (T.unpack err)
            Right asset -> do
              let go pl _ (c0, sc0, b0, h0)
                    | h0 = (pl, (c0, sc0, b0, h0))
                    | otherwise =
                        let (out, pl') = stepScenarioPlayer (1 / 60) pl
                            c1 = c0 + length out.ssoFiredCues
                            sc1 = sc0 || maybe False (.scpIsCut) out.ssoCamera
                            h1 =
                              out.ssoHandedOverToGameplay
                                && out.ssoControlMode == ControlGameplay
                                && not out.ssoPlayerInputBlocked
                            b1 = b0 && (out.ssoHandedOverToGameplay || out.ssoPlayerInputBlocked)
                         in (pl', (c1, sc1, b1, h1))
                  (_, (cTot, sawCut, blockedOk, handed)) =
                    foldl'
                      (\(pl, acc) i -> go pl i acc)
                      (startScenarioPlayer asset, (0 :: Int, False, True, False))
                      [1 .. 75 :: Int]
              cTot @?= 2
              assertBool "saw hard cut" sawCut
              assertBool "input blocked during cutscene" blockedOk
              assertBool "handed over to gameplay" handed
      , testCase "UiWidgets StoneAge componentized widgets & layout metrics" $ do
          let th = defaultUiWidgetTheme
              sv0 = newScrollView "s" (10, 20, 300, 200) 600
              sv1 = scrollByWheel (-100) sv0
              (ty, thPx) = computeScrollbarYMetrics sv1
          assertBool "scroll offset clamped" (sv1.svOffsetY > 0 && sv1.svOffsetY <= 400)
          assertBool "scrollbar thumb valid" (thPx >= 24 && ty > 0)
          length (emitScrollViewQuads sv1 th 10) @?= 3
          let tc = newTabContainer "t" ["A", "B", "C"]
          hitTestTabBar (0, 0, 300, 40) 150 20 tc @?= Just 1
          length (emitTabBarQuads tc.tcBar (0, 0, 300, 40) th 12) @?= 3
          let pm0 = newPopupModal "m" "Title" (100, 100, 400, 300)
              pm1 = openModal pm0
          length (emitPopupModalQuads pm0 (1280, 720) th 5) @?= 0
          length (emitPopupModalQuads pm1 (1280, 720) th 5) @?= 2
          length (emitPopupModalQuads (closeModal pm1) (1280, 720) th 5) @?= 0
          let sl = setSliderValue 0.75 (Slider "sl" 0 1 0.2)
          assertBool "slider norm" (abs (sliderNormalized sl - 0.75) < 1e-4)
          length (emitSliderQuads sl (0, 0, 200, 14) th 20) @?= 3
          length (emitToggleQuads (ToggleSwitch "tg" True) (0, 0, 56, 26) th 20) @?= 2
          selectedDropdownLabel (DropdownComboBox "dd" ["AgX", "ACES"] 1) @?= Just "ACES"
          length (emitStatusBarQuads (StatusBar "sb" 0.5 (0, 1, 0, 1)) (0, 0, 100, 12) th 20) @?= 2
          let q1 = pushToast "hi" 1.0 (ToastQueue [])
              q2 = tickToasts 0.6 q1
              q3 = tickToasts 0.6 q2
          length q2.tqItems @?= 1
          length q3.tqItems @?= 0
      ]
