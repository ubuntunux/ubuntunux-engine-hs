module Main (main) where

import Data.Set qualified as Set
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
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
      ]
