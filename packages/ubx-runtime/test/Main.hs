module Main (main) where

import Control.Concurrent (threadDelay)
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Vector.Storable qualified as VS
import Data.Word (Word8)
import Network.TLS qualified as TLS
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Ids (blake3Hex)
import Ubx.Core.Math (Vec3 (..))
import Ubx.Core.Schema (VirtualAssetIo (..), inMemoryAssetIo)
import Ubx.Runtime
import Ubx.Sim.World (defaultSimConfig, emptySimWorld)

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
      , testCase "SceneLoader loads VFS scene/hfield/model/matinst and hot-reloads on dirty path" $ do
          let vfs =
                inMemoryAssetIo $
                  Map.fromList
                    [
                      ( "assets/scenes/demo.scene"
                      , "{\"schema_version\":2,\"scene_id\":\"demo\",\"hfield_path\":\"assets/scenes/demo.hfield\",\"actors\":[{\"id\":\"hero\",\"mesh_path\":\"assets/meshes/hero.gltf\",\"material_path\":\"assets/material_instances/hero.matinst\",\"transform\":[1,0,-2]}],\"lights\":[{\"name\":\"key\",\"kind\":\"directional\",\"intensity\":1.2}]}"
                      )
                    ,
                      ( "assets/scenes/demo.hfield"
                      , "{\"width\":2,\"height\":2,\"cell_size_m\":1.0,\"origin_xz\":[0,0],\"heights\":[0,0,0,0]}"
                      )
                    ,
                      ( "assets/material_instances/hero.matinst"
                      , "{\"shader\":\"static_pbr\",\"albedo_texture\":\"assets/textures/hero.dds\",\"base_color_factor\":[1,0.5,0.2,1],\"roughness\":0.4,\"metallic\":0.6}"
                      )
                    ,
                      ( "assets/models/hero.model"
                      , "{\"schema_version\":2,\"name\":\"hero\",\"mesh_path\":\"assets/meshes/hero.gltf\",\"colliders\":[{\"shape\":\"capsule\",\"radius\":0.4,\"height\":1.8,\"layer\":\"char\"}],\"sockets\":[{\"name\":\"hand_r\",\"bone\":\"hand_r\",\"offset\":[0,0,0.5]}]}"
                      )
                    ]
          eLoaded <- loadSceneFromVfs vfs "assets/scenes/demo.scene" (emptySimWorld defaultSimConfig)
          case eLoaded of
            Left err -> assertFailure (show err)
            Right (loaded, w1) -> do
              loaded.lsrSceneId @?= "demo"
              length loaded.lsrActors @?= 1
              assertBool "hfield loaded" (isJust loaded.lsrHeightField)
              sceneMeshPaths loaded @?= ["assets/meshes/hero.gltf"]
              br <- newHotReloadBridge
              _ <- bumpReloadGeneration br "assets/unrelated/other.json" 0.2
              eUnrel <- reloadSceneIfDirty vfs br loaded w1
              case eUnrel of
                Left err -> assertFailure (show err)
                Right (didUnrel, loaded2, w2) -> do
                  didUnrel @?= False
                  _ <- bumpReloadGeneration br "assets/material_instances/hero.matinst" 0.3
                  eDirty <- reloadSceneIfDirty vfs br loaded2 w2
                  case eDirty of
                    Left err -> assertFailure (show err)
                    Right (didDirty, loaded3, _) -> do
                      didDirty @?= True
                      loaded3.lsrReloadGeneration @?= 1
      , testCase "AudioDevice headless voice stealing, BGM crossfade, BusComms & SimAudioRouter" $ do
          let clips =
                Map.fromList
                  [ ("hit", synthesizeClip 4096 220 48000)
                  , ("comms", synthesizeClip 4096 1200 48000)
                  , ("bgm_a", synthesizeClip 8192 330 48000)
                  , ("bgm_b", synthesizeClip 8192 440 48000)
                  ]
          ad <- startAudioDevice clips 4 True
          st0 <- audioDeviceStatus ad
          st0.adsBackendMode @?= BackendHeadlessNullSink
          let router0 =
                bindAudioRoute "comms_beep" (AudioRouteEntry "comms" BusComms 0.9 50.0) $
                  bindAudioRoute "impact_hit" (AudioRouteEntry "hit" BusSfx 0.9 50.0) emptySimAudioRouter
              dispatchOne r t = do
                (ok, r') <- dispatchSimAudioEvent (SimAudioEvent t "impact_hit" (Vec3 2 0 1)) ad r
                ok @?= True
                pure r'
          router1 <- foldl (\accM t -> accM >>= (`dispatchOne` t)) (pure router0) [10 .. 21]
          (_, router2) <- dispatchSimAudioEvent (SimAudioEvent 22 "comms_beep" (Vec3 (-2) 1 0)) ad router1
          tel <- pumpHeadlessAudioBlock ad 1024
          assertBool "non-zero stereo RMS" (tel.mtLeftRms > 0.001 && tel.mtRightRms > 0.001)
          okA <- sendAudioCommand ad (CmdCrossfadeBgm "bgm_a" 0.6 0.05)
          okB <- sendAudioCommand ad (CmdCrossfadeBgm "bgm_b" 0.6 0.25)
          okA @?= True
          okB @?= True
          _ <- pumpHeadlessAudioBlock ad 1024
          stMid <- audioDeviceStatus ad
          stMid.adsBgmFading @?= True
          assertBool "voices stolen >= 8" (stMid.adsVoicesStolen >= 8)
          length (routerTransients router2) @?= 13
          stopAudioDevice ad
      , testCase "InputAggregator merges mouse delta, deadzone stick & rebound gamepad button" $ do
          let agg0 = newInputAggregator 1
              agg1 = agg0 {iaRebind = rebindPad "south" ActDodge agg0.iaRebind}
              agg2 = onInputEvent (EvMouseDelta 100 (-20)) agg1
              gp1 = injectSyntheticButton "south" True (injectSyntheticStick 0.8 0.6 agg2.iaGamepad)
              (frame, _) = sampleInputFramePure 42 (agg2 {iaGamepad = gp1})
              (mx, mz) = frame.sifMoveXz
              mag = sqrt (mx * mx + mz * mz)
          frame.sifTick @?= 42
          frame.sifPlayerId @?= 1
          assertBool "aim yaw shifted" (abs (frame.sifAimYawRad - 0.25) < 1.0e-4)
          assertBool "dodge bit set" ((frame.sifButtons .&. btnDodge) /= 0)
          assertBool "move vector normalized" (mag > 0.7 && mag <= 1.0001)
          filterStick 0.15 0.05 0.05 @?= (0.0, 0.0)
      , testCase "PersistenceStore v1/v3 tolerant roundtrip, tamper reject, & options" $ do
          let dir = "tmp/test_p9c_persist_unit"
              v1 =
                "{\"schema_version\":1,\"payload\":{\"slot_name\":\"legacy\",\"difficulty\":\"nightmare_dlc\"}}" ::
                  BS.ByteString
              v3 =
                "{\"schema_version\":3,\"payload\":{\"slot_name\":\"main\",\"difficulty\":\"hard\",\"future_guild_rank\":7}}" ::
                  BS.ByteString
              optRaw = "{\"locale\":\"ko\",\"upscaler_mode\":\"dlss_future\",\"future_hdr_nits\":1000}" :: BS.ByteString
          case (parseSaveTolerant v1, parseSaveTolerant v3, parseOptionsTolerant optRaw) of
            (Right s1, Right s3, Right o) -> do
              s1.sePayload.gssDifficulty @?= DiffUnknown
              assertBool "v3 preserves unknown key" (Map.member "future_guild_rank" s3.sePayload.gssUnknownFields)
              o.uocUpscalerMode @?= UpscalerUnknown
              assertBool "options preserves unknown key" (Map.member "future_hdr_nits" o.uocUnknownFields)
              let store = newPersistenceStore dir
              eWr <- saveAtomic store "main.save.json" 3 "ubx_test" 600 s3.sePayload
              assertBool "atomic save ok" (isRight eWr)
              eLd <- loadTolerant @GenericSaveState store "main.save.json" True
              case eLd of
                Left err -> assertFailure (show err)
                Right lr -> do
                  lr.slrChecksumValid @?= True
                  assertBool
                    "roundtrip kept unknown key"
                    (Map.member "future_guild_rank" lr.slrEnvelope.sePayload.gssUnknownFields)
              raw <- BS.readFile (dir </> "main.save.json")
              BS.writeFile
                (dir </> "tampered.save.json")
                (BC.pack (map (\c -> if c == 'm' then 'X' else c) (BC.unpack raw)))
              eBad <- loadTolerant @GenericSaveState store "tampered.save.json" True
              assertBool "tampered rejected" (isLeft eBad)
              removeDirectoryRecursive dir
            _ -> assertFailure "tolerant parse failed"
      , testCase "DebugConsoleOverlay dispatches commands/queries and emits UI overlay" $ do
          let w0 = emptySimWorld defaultSimConfig
              c0 = toggleConsole newDebugConsole
              (r1, c1, w1) = executeConsoleLine "spawn hero 1.0 0.0 2.0" c0 w0
              (r2, c2, w2) = executeConsoleLine "tuning combat parry_window_ticks 9" c1 w1
              (r3, c3, w3) = executeConsoleLine "entities" c2 w2
              (r4, c4, _) = executeConsoleLine "world" c3 w3
              (quads, labels) = renderConsoleUiCommands 640 360 c4
          assertBool "console commands ok" (r1.cerOk && r2.cerOk && r3.cerOk && r4.cerOk)
          length quads @?= 2
          assertBool "labels emitted" (length labels >= 2)
      , testCase "PipelinedTwoFrameRing runs 60 frames with zero deadlocks" $ do
          eRep <-
            runPipelinedTwoFrameRing
              60
              2000000
              (pure (Right ()))
              (\() _ -> pure (Right 0.25))
              (\() -> pure (0, 0, "null_test_gpu"))
              (\() -> pure ())
              pure
          case eRep of
            Left err -> assertFailure (show err)
            Right rep -> do
              rep.prrFramesRendered @?= 60
              rep.prrTicksSimulated @?= 60
              rep.prrDeadlocks @?= 0
      , testCase "RuntimeAppHooks executes full lifecycle including onPreRender and EvTextChar" $ do
          ctrl <- newShutdownController
          br <- newHotReloadBridge
          _ <- bumpReloadGeneration br "game_data/combat_catalog.json" 0.5
          let vfs = inMemoryAssetIo Map.empty
              hooks =
                RuntimeAppHooks
                  { rahOnInit = \_ -> pure (["init" :: String], 0 :: Int)
                  , rahOnInput = \ev (logEs, n) -> pure (logEs <> [show ev], n)
                  , rahOnHotReload = \_ _ (logEs, n) -> pure (logEs <> ["reload"], n)
                  , rahOnFixedTick = \_ _ (logEs, n) -> pure (logEs <> ["tick"], n + 1)
                  , rahOnPreRender = \(logEs, n) -> pure (logEs <> ["preRender"], n)
                  , rahExtractFrame = \(_, n) -> pure n
                  , rahOnFrameRendered = \_ _ (logEs, n) -> pure (logEs <> ["rendered"], n)
                  , rahOnShutdown = \_ -> pure ()
                  }
          stIn <- hooks.rahOnInput (EvTextChar 'w') =<< hooks.rahOnInput (EvKey KeyJ True) ([], 0)
          fst stIn @?= ["EvKey KeyJ True", "EvTextChar 'w'"]
          let cfg = RuntimeLoopConfig (1.0 / 60.0) 1 1 1
          ((logOut, ticksOut), summ) <-
            runRuntimeAppHeadless cfg vfs (Just br) ctrl hooks (const False) (\_ -> pure ())
          logOut @?= ["init", "reload", "tick", "preRender", "rendered"]
          ticksOut @?= 1
          summ.rrsFramesRendered @?= 1
          summ.rrsTicksSimulated @?= 1
          summ.rrsHotReloads @?= 1
      , testCase "Display monitor selection, Borderless Fullscreen defaults & AssetLayer override" $ do
          parseWindowMode "borderless" @?= Just FullScreenBorderless
          parseWindowMode "windowed" @?= Just Windowed
          parseWindowMode "exclusive" @?= Just FullScreenExclusive
          toggleBorderlessMode FullScreenBorderless @?= Windowed
          toggleBorderlessMode Windowed @?= FullScreenBorderless
          let mons = [MonitorRect 0 1920 0 1920 1080, MonitorRect 1 0 0 2560 1440]
          fmap (.mrIndex) (resolveTargetMonitor Nothing mons) @?= Just 1
          fmap (.mrIndex) (resolveTargetMonitor (Just 0) mons) @?= Just 0
          computeCenteredWindowPos (MonitorRect 0 0 0 1920 1080) 1280 720 @?= (320, 180)
          defaultGraphicsOptionsConfig.gocWindowMode @?= "borderless"
          defaultGraphicsOptionsConfig.gocExposure @?= 0.90
          defaultGraphicsOptionsConfig.gocEnableOutline @?= False
          defaultGraphicsOptionsConfig.gocLutPreset @?= "neutral"
          let tmpBase = "tmp/test_asset_layer_override"
              engDir = tmpBase </> "engine"
              gameDir = tmpBase </> "game"
          createDirectoryIfMissing True (engDir </> "assets")
          createDirectoryIfMissing True (gameDir </> "assets")
          BS.writeFile
            (engDir </> "asset_layer.json")
            "{\"schema_version\":1,\"layer_id\":\"eng\",\"kind\":\"engine\",\"mounts\":[{\"prefix\":\"assets\",\"dir\":\"assets\"}],\"parents\":[],\"allowed_overrides\":[]}"
          BS.writeFile
            (gameDir </> "asset_layer.json")
            "{\"schema_version\":1,\"layer_id\":\"game\",\"kind\":\"game\",\"mounts\":[{\"prefix\":\"assets\",\"dir\":\"assets\"}],\"parents\":[\"../engine\"],\"allowed_overrides\":[\"assets/test.matinst\"]}"
          BS.writeFile (engDir </> "assets" </> "test.matinst") "{\"owner\":\"engine\"}"
          BS.writeFile (gameDir </> "assets" </> "test.matinst") "{\"owner\":\"game\"}"
          eVfs <- openProjectVfs gameDir
          case eVfs of
            Left err -> removeDirectoryRecursive tmpBase >> assertFailure (show err)
            Right (vfs, _) -> do
              got <- vfs.vioReadBytes "assets/test.matinst"
              removeDirectoryRecursive tmpBase
              got @?= Right "{\"owner\":\"game\"}"
      , testCase "filterOsInputEvents drops OS events only when ignore flag is True" $ do
          let evs = [EvKey KeyJ True, EvTextChar 'w', EvFocusChanged False]
          filterOsInputEvents True evs @?= []
          filterOsInputEvents False evs @?= evs
      ]
