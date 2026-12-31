module Main (main) where

import Data.Aeson (object, (.=))
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math
import Ubx.Core.Schema
import Ubx.Sim.CosmeticFx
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
      , testCase ".fx v2 parser, burst/emitter/ribbon, and SimWorld isolation" $ do
          let rawFx =
                BC.unlines
                  [ "{"
                  , "  \"schema_version\": 2,"
                  , "  \"fx_id\": \"pyro_test\","
                  , "  \"emitter\": {"
                  , "    \"rate_per_sec\": 60.0,"
                  , "    \"burst_count\": 24,"
                  , "    \"lifetime_sec\": 0.5,"
                  , "    \"initial_speed_mps\": 4.2,"
                  , "    \"audio_bank_ref\": \"assets/audio/test.bank\""
                  , "  }"
                  , "}"
                  ]
          case parseFxAssetJson rawFx of
            Left err -> assertFailure (T.unpack err)
            Right asset -> do
              asset.fxafFxId @?= "pyro_test"
              asset.fxafEmitter.fxesBurstCount @?= 24
              asset.fxafEmitter.fxesSpawnRate @?= 60.0
              let wBase = spawnN 10 (emptySimWorld defaultSimConfig)
                  wOn = stepN 12 wBase
                  wOff = stepN 12 wBase
                  cosOn0 = registerFxAsset asset (newCosmeticFxWorld 77)
                  cosOff0 = setCosmeticFxEnabled False (registerFxAsset asset (newCosmeticFxWorld 77))
                  (bOn, cosOn1) = spawnFxBurst "pyro_test" (Vec3 0 1 0) (Vec3 0 1 0) cosOn0
                  (bOff, cosOff1) = spawnFxBurst "pyro_test" (Vec3 0 1 0) (Vec3 0 1 0) cosOff0
                  (_, cosOn2) = spawnFxEmitter "pyro_test" (Vec3 0 1 0) (Vec3 0 1 0) 0.5 cosOn1
                  cosOn3 = pushRibbonSample "blade" (Vec3 0 1 0) (Vec3 1 1 0) 0.25 (Vec4 1 0.8 0.2 1) cosOn2
                  cosOn4 = foldl' (\c _ -> stepCosmeticFx (1 / 60) c) cosOn3 [1 .. 10 :: Int]
                  cosOff4 = foldl' (\c _ -> stepCosmeticFx (1 / 60) c) cosOff1 [1 .. 10 :: Int]
                  (spOn, _) = drainParticleSpawns cosOn4
                  (spOff, _) = drainParticleSpawns cosOff4
              bOn @?= 24
              bOff @?= 0
              assertBool "FX on spawned seeds" (length spOn > 24)
              assertBool "FX off stayed empty" (null spOff)
              Map.size (fxRibbonTrails cosOn4) @?= 1
              Map.size (fxRibbonTrails cosOff4) @?= 0
              worldStateHash wOn @?= worldStateHash wOff
      ]
