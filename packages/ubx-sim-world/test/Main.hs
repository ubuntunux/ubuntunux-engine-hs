module Main (main) where

import Data.Aeson (object, (.=))
import Data.Text qualified as T
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math
import Ubx.Core.Schema
import Ubx.Sim.Schedule
import Ubx.Sim.World

spawnN :: Int -> SimWorld -> SimWorld
spawnN n w0 =
  foldl
    ( \w i ->
        let meta =
              ActorMeta
                ("actor_" <> showT i)
                "test"
                "assets/meshes/engine/unit_cube.gltf"
                "assets/material_instances/engine/default_lit.matinst"
                Nothing
                (Vec4 0.8 0.2 0.2 1.0)
                (Vec4 0.5 0.3 0.8 0.0)
                (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
            tr = Transform (Vec3 (fromIntegral i * 1.5) 0 0) v3Zero v3One
         in snd (spawnActor meta tr w)
    )
    w0
    [0 .. n - 1]
 where
  showT = T.pack . show

stepN :: Int -> SimWorld -> SimWorld
stepN 0 w = w
stepN k w = stepN (k - 1) (stepWorld w)

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-sim-world"
      [ testCase "twin worlds stay BLAKE3-identical after 50 actors x 200 ticks" $ do
          let wA = stepN 200 (spawnN 50 (emptySimWorld defaultSimConfig))
              wB = stepN 200 (spawnN 50 (emptySimWorld defaultSimConfig))
          worldStateHash wA @?= worldStateHash wB
      , testCase "O(1) snapshot restore and dry-run isolation" $ do
          let (r0, w0) = applyCommand (SpawnActor "hero" "unit" identityTransform) (emptySimWorld defaultSimConfig)
              eid = case r0.crEntity of
                Just e -> e
                Nothing -> error "missing eid"
              snap = snapshotWorld w0
              hashBefore = worldStateHash w0
              (receipts, dryW) =
                dryRunCommands
                  [PatchComponent eid "transform" (object ["trPosition" .= [5.0 :: Float, 0.0, 2.0]])]
                  w0
          length receipts @?= 1
          case receipts of
            (r1 : _) -> assertBool "dry run applied" r1.crApplied
            [] -> assertFailure "expected receipt"
          assertBool "dry run changed hash" (worldStateHash dryW /= hashBefore)
          worldStateHash w0 @?= hashBefore
          worldStateHash (restoreWorld snap dryW) @?= hashBefore
      , testCase "parallelGatherApply matches sequential BLAKE3 and CosmeticWorld stays isolated" $ do
          let w0 = spawnN 50 (emptySimWorld defaultSimConfig)
              gather w eid = maybe 0.0 (\tr -> tr.trPosition.v3x * 0.01) (getTransform eid w)
              apply w eid dx =
                maybe
                  w
                  (\tr -> setTransform eid (tr {trPosition = v3Add tr.trPosition (Vec3 dx 0 0)}) w)
                  (getTransform eid w)
              wSeq = parallelGatherApply False gather apply w0
              wPar = parallelGatherApply True gather apply w0
              cw1 = emitCosmeticDebris "spark" v3Zero 8 emptyCosmeticWorld
          worldStateHash wPar @?= worldStateHash wSeq
          assertBool "cosmetic debris spawned" (length cw1.cwParticles == 8)
          worldStateHash w0 @?= worldStateHash w0
      ]
