{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Monad (unless, when)
import Data.Aeson (eitherDecodeStrict', object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import Ubx.Core.Ids
import Ubx.Core.Math
import Ubx.Core.Schema
import Ubx.Render
import Ubx.Runtime
import Ubx.Sim.World

data Command
  = DumpSchemas !(Maybe FilePath)
  | HeadlessSim !Int !Int !Bool
  | VerifyGoldenCross !FilePath
  | AssetLayers !FilePath !Bool
  | OffscreenShot !FilePath !Int !Int !FilePath !FilePath !(Maybe FilePath) !(Maybe Text)

cmdParser :: Parser Command
cmdParser =
  subparser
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
      (vfs, _) <- case eVfs of
        Left e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure
        Right x -> pure x
      eShd <- loadStaticPbrShaders mSpirv root
      shaders <- case eShd of
        Left e -> TIO.putStrLn ("SHADER FAIL: " <> e) >> exitFailure
        Right x -> pure x
      let meshPath = fromMaybe "assets/meshes/engine/unit_cube.gltf" mMesh
      mesh <- loadMeshViaVfs vfs meshPath
      let cfg = RendererConfig "ubx-cli-offscreen" (fromIntegral w) (fromIntegral h) True True
      eCtx <- createVkContext cfg [] False
      ctx <- case eCtx of
        Left e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure
        Right x -> pure x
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
 where
  (|>) :: a -> (a -> b) -> b
  x |> f = f x
  mapLeft :: (e -> e') -> Either e a -> Either e' a
  mapLeft f (Left e) = Left (f e)
  mapLeft _ (Right x) = Right x
