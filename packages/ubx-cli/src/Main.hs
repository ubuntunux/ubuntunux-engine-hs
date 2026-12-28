{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import Data.Aeson (Value, eitherDecodeStrict', object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Either (fromRight)
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import ExtraCommands (runGraphExecTest, runIngestRaw, runLiveLinkSmoke, runStudioCommand)
import Options.Applicative
import PhaseCommands (PhaseCommand, phaseCmdParser, runPhaseCommand)
import System.Directory (createDirectoryIfMissing, listDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)
import Ubx.Core.Ids
import Ubx.Core.Math
import Ubx.Core.Schema
import Ubx.Pipeline
import Ubx.Render
import Ubx.Runtime
import Ubx.Sim.Kits
import Ubx.Sim.World

data Command
  = DumpSchemas !(Maybe FilePath)
  | HeadlessSim !Int !Int !Bool
  | VerifyGoldenCross !FilePath
  | AssetLayers !FilePath !Bool
  | OffscreenShot !FilePath !Int !Int !FilePath !FilePath !(Maybe FilePath) !(Maybe Text)
  | AssetDbScan !FilePath !(Maybe FilePath) !(Maybe Text) !(Maybe FilePath)
  | PackUbpk !FilePath !FilePath !Bool
  | WatchSmoke !FilePath
  | BuildAtlas
      !FilePath
      !FilePath
      !(Maybe FilePath)
      !(Maybe FilePath)
      !(Maybe FilePath)
      !(Maybe FilePath)
  | ParallelSim !Int !Int
  | CookShdSuite !FilePath !FilePath
  | IngestRaw !FilePath !Text !FilePath !FilePath
  | LiveLinkSmoke
  | Studio !FilePath !Int !Bool
  | GraphExecTest !FilePath !FilePath !(Maybe FilePath)
  | PhaseCmd !PhaseCommand

cmdParser :: Parser Command
cmdParser =
  (PhaseCmd <$> subparser phaseCmdParser)
    <|> subparser
      ( command
          "dump-schemas"
          (info (DumpSchemas <$> optional (strOption (long "out-dir"))) (progDesc "Dump engine JSON Schemas"))
          <> command
            "headless-sim"
            ( info
                ( HeadlessSim
                    <$> option auto (long "actors" <> value 50)
                    <*> option auto (long "ticks" <> value 10000)
                    <*> switch (long "verify-determinism")
                )
                (progDesc "Run deterministic headless SimWorld benchmark")
            )
          <> command
            "verify-golden-cross"
            ( info
                ( VerifyGoldenCross
                    <$> strOption (long "spec-dir" <> value "ubuntunux-engine-hs/ubuntunux_asset_manager/spec")
                )
                (progDesc "Verify Haskell readers against shared ubuntunux_asset_manager golden fixtures")
            )
          <> command
            "asset-layers"
            ( info
                ( AssetLayers
                    <$> strOption (long "project-root" <> value ".")
                    <*> switch (long "strict")
                )
                (progDesc "Inspect ADR-012 asset_layer.json overlay stack")
            )
          <> command
            "offscreen-shot"
            ( info
                ( OffscreenShot
                    <$> strOption (long "project-root" <> value ".")
                    <*> option auto (long "width" <> value 640)
                    <*> option auto (long "height" <> value 360)
                    <*> strOption (long "out-png" <> value "tmp/latest/ubx_offscreen.png")
                    <*> strOption (long "out-telemetry" <> value "tmp/latest/ubx_telemetry.json")
                    <*> optional (strOption (long "spirv-dir"))
                    <*> optional (strOption (long "mesh"))
                )
                (progDesc "Render a Vulkan 1.3 offscreen frame with VVL checks")
            )
          <> command
            "asset-db-scan"
            ( info
                ( AssetDbScan
                    <$> strOption (long "project-root" <> value ".")
                    <*> optional (strOption (long "external-dir"))
                    <*> optional (strOption (long "impact"))
                    <*> optional (strOption (long "out-json"))
                )
                (progDesc "Scan layered AssetDb with BLAKE3, DAG impact, and Ed25519 signature")
            )
          <> command
            "pack-ubpk"
            ( info
                ( PackUbpk
                    <$> strOption (long "project-root" <> value ".")
                    <*> strOption (long "out-pak" <> value "tmp/latest/project.ubpk")
                    <*> switch (long "verify")
                )
                (progDesc "Pack project assets into a UBPK v1 archive and optionally verify")
            )
          <> command
            "watch-smoke"
            ( info
                (WatchSmoke <$> strOption (long "project-root" <> value "."))
                (progDesc "Verify fsnotify AutoCookWatcher reload latency < 300ms")
            )
          <> command
            "atlas"
            ( info
                ( BuildAtlas
                    <$> strOption (long "project-root" <> value ".")
                    <*> strOption (long "out-html" <> value "tmp/latest/data_atlas.html")
                    <*> optional (strOption (long "filmstrip-png"))
                    <*> optional (strOption (long "filmstrip-meta"))
                    <*> optional (strOption (long "episode-file"))
                    <*> optional (strOption (long "combat-file"))
                )
                (progDesc "Build self-contained 4-view HTML Data Atlas via shared visualize_data.py")
            )
          <> command
            "parallel-sim"
            ( info
                ( ParallelSim
                    <$> option auto (long "actors" <> value 50)
                    <*> option auto (long "ticks" <> value 1000)
                )
                (progDesc "Verify parallelGatherApply vs sequential BLAKE3 determinism")
            )
          <> command
            "cook-shd-suite"
            ( info
                ( CookShdSuite
                    <$> strOption (long "project-root" <> value ".")
                    <*> strOption (long "out-dir" <> value "tmp/latest/cooked_shaders")
                )
                (progDesc "Compile shared ubuntunux_asset_manager shader suite and validate .reflect.json")
            )
          <> command
            "ingest-raw"
            ( info
                ( IngestRaw
                    <$> strOption (long "project-root" <> value ".")
                    <*> strOption (long "mesh" <> value "assets/meshes/dino_lancer_v/tyranno_lancer.gltf")
                    <*> strOption (long "out-png" <> value "tmp/latest/turnaround_4view.png")
                    <*> strOption (long "out-json" <> value "tmp/latest/ingest_raw.json")
                )
                (progDesc "Render a 4-view 1.75m turnaround sheet PNG via Vulkan 1.3 offscreen renderer")
            )
          <> command
            "livelink-smoke"
            (info (pure LiveLinkSmoke) (progDesc "Verify LiveLink TCP NDJSON server loopback roundtrip"))
          <> command
            "studio"
            ( info
                ( Studio
                    <$> strOption (long "project-root" <> value ".")
                    <*> option auto (long "port" <> value 0)
                    <*> switch (long "self-test")
                )
                (progDesc "Serve studio_web HTTP+WebSocket live tuning console or run --self-test")
            )
          <> command
            "graph-exec-test"
            ( info
                ( GraphExecTest
                    <$> strOption (long "project-root" <> value ".")
                    <*> strOption (long "out-dir" <> value "tmp/latest/graphexec")
                    <*> optional (strOption (long "spirv-dir"))
                )
                (progDesc "Execute 6-pass core RenderGraph + 4 optional passes with GPU/CPU PostFX SSIM & VVL 0/0")
            )
      )

main :: IO ()
main = do
  cmd <- execParser (info (cmdParser <**> helper) (progDesc "ubuntunux-engine-hs CLI"))
  case cmd of
    DumpSchemas mDir -> do
      let schemas = dumpCoreSchemas
      case mDir of
        Just dir -> do
          createDirectoryIfMissing True dir
          mapM_
            (\(k, v) -> BL.writeFile (dir </> T.unpack k <> ".schema.json") (encodePretty v))
            (Map.toList schemas)
        Nothing -> pure ()
      BL8.putStrLn
        (encodePretty (object ["schema_count" .= Map.size schemas, "schemas" .= Map.keys schemas]))
    HeadlessSim actors ticks verifyDet -> do
      let buildW =
            foldl'
              ( \w i ->
                  snd
                    ( spawnActor
                        ( ActorMeta
                            ("a" <> T.pack (show i))
                            "unit"
                            "assets/meshes/engine/unit_cube.gltf"
                            "assets/material_instances/engine/default_lit.matinst"
                            Nothing
                            (Vec4 0.7 0.7 0.8 1)
                            (Vec4 0.5 0.2 1 0)
                            (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
                        )
                        (Transform (Vec3 (fromIntegral i * 1.2) 0 0) v3Zero v3One)
                        w
                    )
              )
              (emptySimWorld defaultSimConfig)
              [0 .. actors - 1]
          runN 0 w = w
          runN k w = runN (k - 1) (stepWorld w)
          w1 = runN ticks buildW
          h1 = worldStateHash w1
          detOk = not verifyDet || h1 == worldStateHash (runN ticks buildW)
      BL8.putStrLn
        ( encodePretty
            (object ["actors" .= actors, "ticks" .= ticks, "blake3" .= h1, "determinism_verified" .= detOk])
        )
      unless detOk exitFailure
    VerifyGoldenCross specDir -> do
      let fdir = specDir </> "golden_fixtures"
      spvBytes <- BS.readFile (fdir </> "sample_static_pbr.vert.spv")
      reflBytes <- BS.readFile (fdir </> "sample_static_pbr.vert.reflect.json")
      ddsBytes <- BS.readFile (fdir </> "sample_albedo.dds")
      tailBytes <- BS.readFile (fdir </> "sample_albedo.tail.dds")
      hfBytes <- BS.readFile (fdir </> "sample_terrain.hfield")
      pakBytes <- BS.readFile (fdir </> "sample_pack.ubpk")
      let check :: Either Text a -> IO a
          check (Right x) = pure x
          check (Left e) = TIO.putStrLn ("FAIL: " <> e) >> exitFailure
      refl <- check (eitherDecodeStrict' @ShaderReflectArtifact reflBytes |> mapLeft T.pack)
      check (validateShaderArtifact refl spvBytes)
      dds <- check (parseDdsDx10 ddsBytes)
      tailDds <- check (parseDdsDx10 tailBytes)
      hf <- check (eitherDecodeStrict' @HeightField hfBytes |> mapLeft T.pack)
      pak <- check (parseUbpkV1 pakBytes)
      let sampleOk = case sampleHeightBilinear hf 1.5 1.5 of
            Just v -> abs (v - 3.0) < 1e-4
            Nothing -> False
          holeOk = case sampleHeightBilinear hf 2.5 0.5 of
            Nothing -> True
            Just _ -> False
          pakPayloadOk = Map.member "data/sample_a.json" pak.ubpkPayloads
          ok =
            dds.ddsWidth == 16
              && dds.ddsDxgiFormat == 99
              && tailDds.ddsWidth <= 64
              && sampleOk
              && holeOk
              && pak.ubpkVersion == 1
              && pakPayloadOk
      BL8.putStrLn
        $ encodePretty
        $ object
          [ "haskell_golden_verified" .= ok
          , "spv_blake3" .= blake3Hex spvBytes
          , "dds_width" .= dds.ddsWidth
          , "dds_dxgi_format" .= dds.ddsDxgiFormat
          , "hfield_sample_ok" .= sampleOk
          , "hfield_hole_ok" .= holeOk
          , "ubpk_entries" .= length pak.ubpkRecords
          ]
      unless ok exitFailure
    AssetLayers root strictMode -> do
      eSum <- inspectLayerStack root
      case eSum of
        Left err -> TIO.putStrLn ("FAIL: " <> err) >> exitFailure
        Right s -> do
          BL8.putStrLn (encodePretty s)
          when (strictMode && s.lssUnexpectedOverrideCount > 0) exitFailure
    OffscreenShot root w h outPng outTel mSpirv mMesh -> do
      eVfs <- openProjectVfs root
      (vfs, _) <- either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure eVfs
      eShd <- loadStaticPbrShaders mSpirv root
      shaders <- either (\e -> TIO.putStrLn ("SHADER FAIL: " <> e) >> exitFailure) pure eShd
      let meshPath = fromMaybe "assets/meshes/engine/unit_cube.gltf" mMesh
      mesh <- loadMeshViaVfs vfs meshPath
      let cfg = RendererConfig "ubx-cli-offscreen" (fromIntegral w) (fromIntegral h) True True
      ctx <-
        createVkContext cfg [] False >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure
      r <- createOffscreenRenderer ctx (fromIntegral w) (fromIntegral h) shaders mesh
      let w0 =
            snd
              ( spawnActor
                  ( ActorMeta
                      "unit_cube"
                      "prop"
                      meshPath
                      "assets/material_instances/engine/default_lit.matinst"
                      Nothing
                      (Vec4 0.85 0.35 0.25 1)
                      (Vec4 0.4 0.4 1 0)
                      (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
                  )
                  (Transform (Vec3 0 0 0) (Vec3 0 0.45 0) (Vec3 1.4 1.4 1.4))
                  (emptySimWorld defaultSimConfig)
              )
          cam =
            CameraState
              (Vec3 0 2.0 (-4.2))
              (Vec3 0 0.7 0)
              (Vec3 0 1 0)
              50
              0.1
              100
              (safeNormalize (Vec3 0.5 0.8 (-0.6)))
              1.2
          pkt = extractRenderPacket cam (Vec4 0.14 0.18 0.24 1) w0
      res <- renderOffscreenFrame r pkt
      createDirectoryIfMissing True (takeDirectory outPng)
      createDirectoryIfMissing True (takeDirectory outTel)
      BS.writeFile outPng res.ofrPngBytes
      BL.writeFile outTel (encodePretty res.ofrTelemetry)
      destroyOffscreenRenderer r
      destroyVkContext ctx
      BL8.putStrLn (encodePretty res.ofrTelemetry)
      unless
        (res.ofrTelemetry.ortValidationErrors == 0 && res.ofrTelemetry.ortValidationWarnings == 0)
        exitFailure
    AssetDbScan root mExt mImpact mOut -> do
      case mExt of
        Just extDir -> do
          res <- scanDirectoryBlake3 extDir 500
          case res of
            Left e -> TIO.putStrLn ("EXT SCAN FAIL: " <> e) >> exitFailure
            Right (cnt, hash) -> do
              let val = object ["external_dir" .= extDir, "file_count" .= cnt, "blake3" .= hash]
              BL8.putStrLn (encodePretty val)
        Nothing -> do
          snap0 <- scanProjectLayers root 1 >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
          kp <- generateEd25519KeyPair
          let signed = signAssetDbSnapshot kp snap0
              sigOk = either (const False) (const True) (verifyAssetDbSnapshot signed)
              impVal = fmap (computeImpact signed) mImpact
              outObj =
                object
                  [ "entry_count" .= length signed.adsEntries
                  , "root_blake3" .= signed.adsRootBlake3
                  , "ed25519_verified" .= sigOk
                  , "impact" .= impVal
                  , "entries" .= signed.adsEntries
                  ]
          case mOut of
            Just fp -> createDirectoryIfMissing True (takeDirectory fp) >> BL.writeFile fp (encodePretty outObj)
            Nothing -> pure ()
          BL8.putStrLn
            ( encodePretty
                ( object
                    [ "entry_count" .= length signed.adsEntries
                    , "root_blake3" .= signed.adsRootBlake3
                    , "ed25519_verified" .= sigOk
                    , "impact" .= impVal
                    ]
                )
            )
          unless sigOk exitFailure
    PackUbpk root outPak doVerify -> do
      (vfs, _) <- openProjectVfs root >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
      snap <- scanProjectLayers root 1 >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
      items <-
        mapM
          (\e -> vfs.vioReadBytes e.adeLogicalPath >>= \r -> pure (e.adeLogicalPath, fromRight "" r))
          snap.adsEntries
      let manifest =
            object
              ["schema_version" .= (1 :: Int), "root_blake3" .= snap.adsRootBlake3, "entry_count" .= length items]
          pak = packUbpkV1 manifest items
      createDirectoryIfMissing True (takeDirectory outPak)
      BS.writeFile outPak pak
      ok <-
        if doVerify
          then pure (either (const False) (const True) (verifyAndOpenUbpkVfs pak))
          else pure True
      BL8.putStrLn
        ( encodePretty
            (object ["out_pak" .= outPak, "bytes" .= BS.length pak, "entries" .= length items, "verified" .= ok])
        )
      unless ok exitFailure
    WatchSmoke _root -> do
      let probeDir = "tmp/ubx_watch_smoke"
      createDirectoryIfMissing True probeDir
      br <- newHotReloadBridge
      w <- startLayerWatcher [probeDir] br
      threadDelay 40000
      t0 <- getCurrentTime
      BS.writeFile (probeDir </> "hot.json") "{\"hot\":true}\n"
      let waitHit n
            | n <= (0 :: Int) = pure 0
            | otherwise = do
                (g, _, _) <- readReloadGeneration br
                if g > 0 then pure g else threadDelay 5000 >> waitHit (n - 1)
      g <- waitHit 60
      t1 <- getCurrentTime
      stopLayerWatcher w
      removeDirectoryRecursive probeDir
      let latencyMs = realToFrac (diffUTCTime t1 t0) * 1000.0 :: Double
          ok = g > 0 && latencyMs < 300.0
      BL8.putStrLn
        (encodePretty (object ["generation" .= g, "latency_ms" .= latencyMs, "under_300ms" .= ok]))
      unless ok exitFailure
    BuildAtlas root outHtml mFilmPng mFilmMeta mEp mCombat -> do
      snap <- scanProjectLayers root 1 >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
      let readJsonOpt mFp = case mFp of
            Nothing -> pure Nothing
            Just fp -> (eitherDecodeStrict' @Value <$> BS.readFile fp) <&> either (const Nothing) Just
      epVal <- readJsonOpt mEp
      combatVal <- readJsonOpt mCombat
      filmObj <- case mFilmPng of
        Nothing -> pure Nothing
        Just fp -> do
          b64 <- TE.decodeUtf8 . B64.encode <$> BS.readFile fp
          metaVal <- readJsonOpt mFilmMeta
          pure (Just (object ["png_base64" .= b64, "meta" .= metaVal]))
      let bundle =
            object
              [ "assets"
                  .= [ object
                         [ "path" .= e.adeLogicalPath
                         , "kind" .= e.adeKind
                         , "size_bytes" .= e.adeSizeBytes
                         , "vram_bytes" .= e.adeSizeBytes
                         , "tags" .= [e.adeKind]
                         , "refs" .= e.adeRefs
                         ]
                     | e <- snap.adsEntries
                     ]
              , "episode_catalog" .= epVal
              , "combat_catalog" .= combatVal
              , "filmstrip" .= filmObj
              , "diagnostics" .= ([] :: [Text])
              ]
          bundlePath = takeDirectory outHtml </> "atlas_bundle.json"
          script = root </> "ubuntunux-engine-hs" </> "ubuntunux_asset_manager" </> "tools" </> "visualize_data.py"
      createDirectoryIfMissing True (takeDirectory outHtml)
      BL.writeFile bundlePath (encodePretty bundle)
      (ec, out, err) <-
        readProcessWithExitCode "python3" [script, "--bundle", bundlePath, "--out-html", outHtml] ""
      case ec of
        ExitSuccess ->
          BL8.putStrLn
            ( encodePretty
                (object ["out_html" .= outHtml, "asset_count" .= length snap.adsEntries, "bundle_json" .= bundlePath])
            )
        ExitFailure _ -> TIO.putStrLn ("ATLAS FAIL: " <> T.pack (out <> err)) >> exitFailure
    ParallelSim actors ticks -> do
      let meta =
            ActorMeta
              "npc"
              "unit"
              "assets/meshes/engine/unit_cube.gltf"
              "assets/material_instances/engine/default_lit.matinst"
              Nothing
              (Vec4 0.7 0.7 0.8 1)
              (Vec4 0.5 0.2 1 0)
              (Aabb (Vec3 (-0.5) 0 (-0.5)) (Vec3 0.5 1 0.5))
          w0 =
            foldl'
              (\w i -> snd (spawnActor meta (Transform (Vec3 (fromIntegral i * 1.1) 0 0) v3Zero v3One) w))
              (emptySimWorld defaultSimConfig)
              [0 .. actors - 1]
          hSeq = worldStateHash (runParallelNpcSim False (fromIntegral ticks) w0)
          hPar = worldStateHash (runParallelNpcSim True (fromIntegral ticks) w0)
          ok = hSeq == hPar
      BL8.putStrLn
        ( encodePretty
            ( object
                [ "actors" .= actors
                , "ticks" .= ticks
                , "blake3_seq" .= hSeq
                , "blake3_par" .= hPar
                , "deterministic" .= ok
                ]
            )
        )
      unless ok exitFailure
    CookShdSuite root outDir -> do
      let suiteDir = root </> "ubuntunux-engine-hs" </> "ubuntunux_asset_manager" </> "shaders"
      createDirectoryIfMissing True outDir
      cookRes <- runForgeCookShd root suiteDir outDir
      case cookRes of
        Left e -> TIO.putStrLn ("COOK-SHD FAIL: " <> e) >> exitFailure
        Right _ -> do
          entries <- listDirectory outDir
          let reflFiles = [outDir </> f | f <- entries, ".reflect.json" `T.isSuffixOf` T.pack f]
          checks <-
            mapM
              ( \rf -> do
                  let spvFile = T.unpack (T.replace ".reflect.json" ".spv" (T.pack rf))
                  rb <- BS.readFile rf
                  sb <- BS.readFile spvFile
                  pure $ case eitherDecodeStrict' @ShaderReflectArtifact rb of
                    Left err -> Just (T.pack rf <> ": " <> T.pack err)
                    Right art -> either (\e -> Just (T.pack rf <> ": " <> e)) (const Nothing) (validateShaderArtifact art sb)
              )
              reflFiles
          let errs = catMaybes checks
              ok = not (null reflFiles) && null errs
          BL8.putStrLn
            ( encodePretty
                ( object
                    ["out_dir" .= outDir, "reflections_checked" .= length reflFiles, "diagnostics" .= errs, "ok" .= ok]
                )
            )
          unless ok exitFailure
    IngestRaw root meshPath outPng outJson -> runIngestRaw root meshPath outPng outJson
    LiveLinkSmoke -> runLiveLinkSmoke
    Studio root port selfTest -> runStudioCommand root port selfTest
    GraphExecTest root outDir mSpirv -> runGraphExecTest root outDir mSpirv
    PhaseCmd pc -> runPhaseCommand pc
 where
  (|>) :: a -> (a -> b) -> b
  x |> f = f x
  mapLeft :: (e -> e') -> Either e a -> Either e' a
  mapLeft f (Left e) = Left (f e)
  mapLeft _ (Right x) = Right x
