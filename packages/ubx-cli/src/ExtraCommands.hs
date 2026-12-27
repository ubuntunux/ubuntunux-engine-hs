-- | Companion handler module for `ubx-cli` keeping `Main.hs` well below 600 LOC.
module ExtraCommands
  ( runIngestRaw
  , runLiveLinkSmoke
  , runStudioCommand
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Either (isRight)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory)
import Ubx.Core.Math (Vec4 (..))
import Ubx.Render
import Ubx.Runtime

runIngestRaw :: FilePath -> Text -> FilePath -> FilePath -> IO ()
runIngestRaw root meshLogical outPng outJson = do
  (vfs, _) <-
    openProjectVfs root >>= either (\e -> TIO.putStrLn ("VFS FAIL: " <> e) >> exitFailure) pure
  shaders <-
    loadStaticPbrShaders Nothing root
      >>= either (\e -> TIO.putStrLn ("SHADER FAIL: " <> e) >> exitFailure) pure
  mesh <- loadMeshViaVfs vfs meshLogical
  ctx <-
    createVkContext (RendererConfig "ubx-ingest-raw" 320 180 True True) [] False
      >>= either (\e -> TIO.putStrLn ("VK FAIL: " <> e) >> exitFailure) pure
  r <- createOffscreenRenderer ctx 320 180 shaders mesh
  (png, avgMs, errs, warns) <- renderTurnaroundSheet4 r (Vec4 0.80 0.18 0.14 1.0)
  destroyOffscreenRenderer r
  destroyVkContext ctx
  createDirectoryIfMissing True (takeDirectory outPng)
  createDirectoryIfMissing True (takeDirectory outJson)
  BS.writeFile outPng png
  let report =
        object
          [ "mesh" .= meshLogical
          , "out_png" .= outPng
          , "avg_gpu_ms" .= avgMs
          , "validation_errors" .= errs
          , "validation_warnings" .= warns
          , "ok" .= (errs == 0 && warns == 0)
          ]
  BL.writeFile outJson (encodePretty report)
  BL8.putStrLn (encodePretty report)
  unless (errs == 0 && warns == 0) exitFailure

runLiveLinkSmoke :: IO ()
runLiveLinkSmoke = do
  srv <- startLiveLinkServer 0
  let msgs =
        [ ObjectTransformUpdate "tyranno_lancer" [0, 0, -4.5]
        , LightUpdate "studio_key" 4000.0 1.25
        , FxParamUpdate "pyro_explosion" "burst_scale" 1.2
        , AssetExported "assets/meshes/dino_lancer_v/tyranno_lancer.gltf"
        ]
  res <- mapM (sendLiveLinkNdjson srv.llsPort) msgs
  threadDelay 40000
  got <- readLiveLinkMessages srv
  stopLiveLinkServer srv
  let ok = all isRight res && length got == 4
  BL8.putStrLn (encodePretty (object ["port" .= srv.llsPort, "received" .= length got, "ok" .= ok]))
  unless ok exitFailure

runStudioCommand :: FilePath -> Int -> Bool -> IO ()
runStudioCommand root port selfTest = do
  if selfTest
    then do
      res <- runStudioSelfTest root
      BL8.putStrLn
        $ encodePretty
        $ object
          [ "ok" .= res.sstOk
          , "port" .= res.sstPort
          , "http_200" .= res.sstHttpStatusOk
          , "html_no_placeholder_left" .= res.sstHtmlNoPlaceholderLeft
          , "ws_snapshot" .= res.sstWsSnapshotReceived
          , "ws_param_updated" .= res.sstWsParamUpdated
          , "ws_preset_applied" .= res.sstWsPresetApplied
          , "final_generation" .= res.sstFinalGeneration
          ]
      unless res.sstOk exitFailure
    else do
      srv <- startStudioServer root port
      TIO.putStrLn ("StudioServer listening on http://127.0.0.1:" <> T.pack (show srv.stsPort))
      threadDelay 600000000
      stopStudioServer srv
