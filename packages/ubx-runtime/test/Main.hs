module Main (main) where

import Control.Concurrent (threadDelay)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft, isRight)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Vector.Storable qualified as VS
import Data.Word (Word8)
import Network.TLS qualified as TLS
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Ids (blake3Hex)
import Ubx.Runtime

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-runtime"
      [ testCase "lz4 roundtrip and decompression-bomb rejection" $ do
          let sample = BC.concat (replicate 40 "DINO_LANCER_V_TOKUSATSU_")
              comp = lz4Compress sample
          lz4DecompressMax (BS.length sample) comp @?= Right sample
          assertBool "rejects bomb above cap" (isLeft (lz4DecompressMax 16 comp))
      , testCase "TLS 1.3 policy rejects downgrade to TLS 1.2" $ do
          assertBool "TLS 1.3 accepted" (isRight (validateTls13Config defaultTls13Config))
          assertBool
            "TLS 1.2 rejected"
            (isLeft (validateTls13Config (defaultTls13Config {tscAllowedVersions = [TLS.TLS12]})))
          assertBool "client params build" (isRight (mkTls13ClientParams "cdn.example.invalid" ""))
      , testCase "Ed25519 + BLAKE3 + LZ4 signed blob tamper rejection" $ do
          kp <- generateEd25519KeyPair
          let raw = "E-03 miniature plaza payload"
              comp = lz4Compress raw
              sig = signPayloadEd25519 kp comp
              pub = publicKeyBytes kp
          verifySignedBlob 1024 pub (blake3Hex raw) sig comp @?= Right raw
          let bad = BC.cons 'X' (BS.drop 1 comp)
          assertBool "tampered payload rejected" (isLeft (verifySignedBlob 1024 pub (blake3Hex raw) sig bad))
      , testCase "L3 disk cache honors pinning and LRU eviction" $ do
          let dir = "tmp/test_l3_cache_unit"
          createDirectoryIfMissing True dir
          c0 <- openL3Cache dir 46
          (kPin, c1) <- putL3Cache c0 True "PINNED_DATA_1234567890"
          (kOld, c2) <- putL3Cache c1 False "OLD_DATA_1234567890"
          (kNew, c3) <- putL3Cache c2 False "NEW_DATA_1234567890"
          resPin <- getL3Cache 1024 kPin c3
          assertBool "pinned stays cached" (isRight resPin)
          resNew <- getL3Cache 1024 kNew c3
          assertBool "newest stays cached" (isRight resNew)
          resOld <- getL3Cache 1024 kOld c3
          assertBool "oldest unpinned evicted" (isLeft resOld)
          removeDirectoryRecursive dir
      , testCase "4-lane loader promotes placeholder atomically by priority" $ do
          loader <- newFourLaneLoader
          _ <- submitLoadRequest loader LaneBackground "bg.bin"
          _ <- submitLoadRequest loader LaneImmediate "imm.bin"
          st0 <- lookupSlotState loader "imm.bin"
          st0 @?= Just SlotPlaceholder
          p1 <- processNextLoad loader (\p -> pure (Right (BC.pack ("loaded:" <> show p))))
          p1 @?= Just "imm.bin"
          st1 <- lookupSlotState loader "imm.bin"
          assertBool "imm promoted to ready" $ case st1 of
            Just (SlotReady _) -> True
            _ -> False
      , testCase "fsnotify AutoCookWatcher detects change in < 300ms" $ do
          let dir = "tmp/test_watcher_unit"
          createDirectoryIfMissing True dir
          br <- newHotReloadBridge
          w <- startLayerWatcher [dir] br
          threadDelay 50000
          t0 <- getCurrentTime
          BS.writeFile (dir </> "probe.json") "{\"ok\":true}\n"
          let waitChange attempts
                | attempts <= (0 :: Int) = pure 0
                | otherwise = do
                    (g, _, _) <- readReloadGeneration br
                    if g > 0
                      then pure g
                      else threadDelay 10000 >> waitChange (attempts - 1)
          g <- waitChange 30
          t1 <- getCurrentTime
          stopLayerWatcher w
          removeDirectoryRecursive dir
          let ms = realToFrac (diffUTCTime t1 t0) * 1000.0 :: Double
          assertBool "watcher fired" (g > 0)
          assertBool ("latency < 300ms, got " <> show ms) (ms < 300.0)
      , testCase "LiveLink TCP NDJSON server receives all 4 message kinds" $ do
          srv <- startLiveLinkServer 0
          let msgs =
                [ ObjectTransformUpdate "tyranno_lancer" [0, 0, -4.5]
                , LightUpdate "studio_key" 4000.0 1.25
                , FxParamUpdate "pyro_explosion" "burst_scale" 1.2
                , AssetExported "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
                ]
          res <- mapM (sendLiveLinkNdjson srv.llsPort) msgs
          assertBool "all sends succeeded" (all isRight res)
          threadDelay 40000
          got <- readLiveLinkMessages srv
          stopLiveLinkServer srv
          length got @?= 4
      , testCase "3D spatial audio mixer & 1970s radio bandpass pan properly" $ do
          let tone = synthesizeToneSamples 1024 440.0 48000.0
              srcR = SpatialAudioSource "right" (8.0, 0.0, 0.0) 1.0 True tone
              (_, summary) = mixSpatialSources (0.0, 0.0, 0.0) [srcR]
          assertBool "right speaker louder than left" (summary.amsRightEnergy > summary.amsLeftEnergy)
          assertBool "peak within [-1,1]" (summary.amsPeak > 0.0 && summary.amsPeak <= 1.0)
      , testCase "TwoFrameRenderRing, UDP 3-player rollback & PlaytestWatchdog" $ do
          ring <- newTwoFrameRenderRing 2048
          ok1 <- submitFrameToRing ring (RingSlot 1 512 ("f1" :: BS.ByteString))
          ok2 <- submitFrameToRing ring (RingSlot 2 512 ("f2" :: BS.ByteString))
          ok1 @?= True
          ok2 @?= True
          _ <- consumeFrameFromRing ring
          st <- readRingStats ring
          st.rrsConsumedFrames @?= 1
          rb <- runUdpRollbackSmoke
          rb.rsrRollbackTriggered @?= True
          rb.rsrUploadRejectedOversize @?= True
          rb.rsrUploadRejectedInvalidPlayer @?= True
          let vOk = evaluateWatchdog defaultWatchdogThresholds (sampleFromFrameTimes 0 0.0 0 [16.5, 16.0, 16.2])
          vOk.wvOk @?= True
          sfr <- newStorableFrameRing 4 (0 :: Word8)
          p0 <- writeStorableRingSlot sfr (VS.fromList [1, 2, 3, 4])
          p1 <- writeStorableRingSlot sfr (VS.fromList [9, 8, 7, 6])
          p0 @?= 0
          p1 @?= 1
          snap0 <- readStorableRingSlot sfr 0
          snap1 <- readStorableRingSlot sfr 1
          VS.toList snap0 @?= [1, 2, 3, 4]
          VS.toList snap1 @?= [9, 8, 7, 6]
      , testCase "StudioServer serves HTML and passes RFC 6455 WS roundtrip self-test" $ do
          res <- runStudioSelfTest "../.."
          res.sstOk @?= True
          res.sstHttpStatusOk @?= True
          res.sstHtmlNoPlaceholderLeft @?= True
          res.sstWsParamUpdated @?= True
          res.sstWsPresetApplied @?= True
      ]
