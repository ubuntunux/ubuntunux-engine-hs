-- | `ubx-cli phase9c-verify`: `.scenario` v2 `ScenarioPlayer` (Catmull-Rom + hard cut +
-- `ControlMode` handover + on-disk `ep01_rail_launch.scenario`), version-tolerant atomic
-- `PersistenceStore`, `DebugConsoleOverlay`, and 120-frame multithreaded Vulkan 1.3
-- `PipelinedTwoFrameRing` (`VVL 0/0`).
module Phase9cCmd
  ( runPhase9cVerify
  )
where

import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Ids (blake3Hex, mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4FromTranslation
  , v3One
  , v3Zero
  )
import Ubx.Core.Schema
  ( CameraState (..)
  , DrawItem (..)
  , OffscreenRenderTelemetry (..)
  , RenderFramePacket (..)
  )
import Ubx.Render
  ( OffscreenFrameResult (..)
  , RendererConfig (..)
  , ValidationCounters (..)
  , VkContext (..)
  , VkOffscreenRenderer (..)
  , createOffscreenRenderer
  , createVkContext
  , destroyOffscreenRenderer
  , destroyVkContext
  , loadGraphicsShaderPair
  , proceduralUnitCube
  , readValidationCounters
  , renderOffscreenFrameRgba
  )
import Ubx.Runtime
  ( ConsoleExecReport (..)
  , GenericSaveState (..)
  , OptionsUpscalerMode (..)
  , PipelinedRingReport (..)
  , SaveDifficulty (..)
  , SaveEnvelope (..)
  , SaveLoadResult (..)
  , UserOptionsConfig (..)
  , executeConsoleLine
  , loadTolerant
  , newDebugConsole
  , newPersistenceStore
  , parseOptionsTolerant
  , parseSaveTolerant
  , renderConsoleUiCommands
  , runPipelinedTwoFrameRing
  , saveAtomic
  , toggleConsole
  )
import Ubx.Sim.Kits
  ( ControlMode (..)
  , ScenarioCameraPose (..)
  , ScenarioPlayer
  , ScenarioStepOutput (..)
  , parseScenarioJson
  , startScenarioPlayer
  , stepScenarioPlayer
  )
import Ubx.Sim.World (defaultSimConfig, emptySimWorld, orderedEntities)

inlineScenarioJson :: BS.ByteString
inlineScenarioJson =
  "{\"schema_version\":2,\"scenario_id\":\"earth_demon_intro\",\"fps\":60.0,\"duration_sec\":1.2,\"control_mode_locks\":[{\"start_sec\":0.0,\"end_sec\":1.19,\"mode\":\"scenario_cutscene\",\"block_player_input\":true}],\"camera_track\":[{\"time_sec\":0.0,\"position\":[0.0,2.5,-12.0],\"target\":[0.0,1.2,0.0],\"fov_deg\":55.0},{\"time_sec\":0.45,\"position\":[4.0,3.0,-7.5],\"target\":[0.0,1.5,0.0],\"fov_deg\":48.0},{\"time_sec\":0.85,\"position\":[-4.5,2.2,-5.0],\"target\":[0.0,1.4,0.0],\"fov_deg\":40.0,\"is_cut\":true},{\"time_sec\":1.2,\"position\":[-2.0,2.0,-6.0],\"target\":[0.0,1.3,0.0],\"fov_deg\":50.0}],\"actor_tracks\":[{\"actor_id\":\"allied_vanguard\",\"keys\":[{\"time_sec\":0.0,\"position\":[0.0,0.0,-3.0],\"yaw_rad\":0.0,\"anim_clip\":\"idle\"},{\"time_sec\":1.2,\"position\":[0.0,0.0,1.0],\"yaw_rad\":0.6,\"anim_clip\":\"walk\"}]}],\"cues\":[{\"time_sec\":0.25,\"name\":\"boss_roar_quake\"},{\"time_sec\":0.85,\"name\":\"camera_cut_reveal\"}]}"

runScenarioLoop :: Int -> ScenarioPlayer -> (Int, Bool, Bool, Bool)
runScenarioLoop maxTicks pl0 = go maxTicks pl0 0 False True False
 where
  go 0 _ cues sawCut blockedOk handed = (cues, sawCut, blockedOk, handed)
  go n pl cues sawCut blockedOk _ =
    let (out, pl') = stepScenarioPlayer (1.0 / 60.0) pl
        cues' = cues + length out.ssoFiredCues
        sawCut' = sawCut || maybe False (.scpIsCut) out.ssoCamera
     in if out.ssoHandedOverToGameplay
          then
            let handOk = out.ssoControlMode == ControlGameplay && not out.ssoPlayerInputBlocked
             in (cues', sawCut', blockedOk, handOk)
          else go (n - 1) pl' cues' sawCut' (blockedOk && out.ssoPlayerInputBlocked) False

mkRingPacket :: Word64 -> RenderFramePacket
mkRingPacket tick =
  let t = fromIntegral tick * (1.0 / 60.0) :: Float
      m = mat4FromTranslation (Vec3 (sin (t * 2.0) * 1.5) 0.0 0.0)
      cam =
        CameraState
          { camPosition = Vec3 0.0 2.8 (-6.5)
          , camTarget = Vec3 0.0 0.8 0.0
          , camUp = Vec3 0.0 1.0 0.0
          , camFovDeg = 48.0
          , camNear = 0.2
          , camFar = 100.0
          , camSunDir = Vec3 0.45 0.78 0.42
          , camSunIntensity = 1.6
          }
      draw =
        DrawItem
          { diEntityId = mkHandle 1 1
          , diLabel = "p9c_cube"
          , diMeshPath = "assets/meshes/engine/unit_cube.gltf"
          , diMaterialPath = "assets/material_instances/engine/default_lit.matinst"
          , diTexturePath = Nothing
          , diWorldMatrix = m
          , diPrevWorldMatrix = m
          , diCameraRelativeMatrix = m
          , diPrevCameraRelativeMatrix = m
          , diBaseColorFactor = Vec4 0.9 0.75 0.35 1.0
          , diPbrParams = Vec4 0.45 0.25 0.9 0.0
          , diLocalAabb = Aabb v3Zero v3One
          }
   in RenderFramePacket tick (blake3Hex "p9c") cam (Vec4 0.09 0.11 0.16 1.0) [draw]

runPhase9cVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase9cVerify root outDir mSpirv = do
  createDirectoryIfMissing True outDir

  -- 1. `.scenario` v2 inline + on-disk `ep01_rail_launch.scenario`
  asset <- case parseScenarioJson inlineScenarioJson of
    Left err -> TIO.putStrLn ("ERROR parsing inline scenario: " <> err) >> exitFailure
    Right a -> pure a
  let (cuesFired, sawCut, blockedOk, handedOver) = runScenarioLoop 90 (startScenarioPlayer asset)
      ep01Path = root </> "assets" </> "scenarios" </> "dino_lancer_v" </> "ep01_rail_launch.scenario"
  ep01Exists <- doesFileExist ep01Path
  ep01Ok <-
    if not ep01Exists
      then pure True
      else do
        raw <- BS.readFile ep01Path
        case parseScenarioJson raw of
          Left _ -> pure False
          Right epA ->
            let (ec, _, _, eh) = runScenarioLoop 320 (startScenarioPlayer epA)
             in pure (ec >= 2 && eh)

  -- 2. Version-tolerant atomic Save/Options persistence
  let v1Bytes = "{\"schema_version\":1,\"payload\":{\"slot_name\":\"legacy\",\"difficulty\":\"nightmare_dlc\"}}"
      v3Bytes =
        "{\"schema_version\":3,\"payload\":{\"slot_name\":\"main_slot\",\"scene_path\":\"assets/scenes/crater_lake_rim.scene\",\"difficulty\":\"hard\",\"future_guild_rank\":7}}"
      optBytes = "{\"locale\":\"ko\",\"upscaler_mode\":\"dlss_future\",\"future_hdr_nits\":1000}"
  v1Env <- either (\e -> TIO.putStrLn e >> exitFailure) pure (parseSaveTolerant v1Bytes)
  v3Env <- either (\e -> TIO.putStrLn e >> exitFailure) pure (parseSaveTolerant v3Bytes)
  opts <- either (\e -> TIO.putStrLn e >> exitFailure) pure (parseOptionsTolerant optBytes)
  let saveV1UnknownEnum = v1Env.sePayload.gssDifficulty == DiffUnknown
      saveV3Preserved = Map.member "future_guild_rank" v3Env.sePayload.gssUnknownFields
      optionsTolerant =
        opts.uocUpscalerMode == UpscalerUnknown && Map.member "future_hdr_nits" opts.uocUnknownFields
      store = newPersistenceStore (outDir </> "saves")
  eWr <- saveAtomic store "main.save.json" 3 "dino_lancer_v" 600 v3Env.sePayload
  eLd <- loadTolerant @GenericSaveState store "main.save.json" True
  let saveChecksumOk = case (eWr, eLd) of
        (Right _, Right lr) ->
          lr.slrChecksumValid && Map.member "future_guild_rank" lr.slrEnvelope.sePayload.gssUnknownFields
        _ -> False
  savedRaw <- BS.readFile (outDir </> "saves" </> "main.save.json")
  let tamperedBytes = BS.map (\b -> if b == 109 then 120 else b) savedRaw
  BS.writeFile (outDir </> "saves" </> "tampered.save.json") tamperedBytes
  eTamper <- loadTolerant @GenericSaveState store "tampered.save.json" True
  let saveTamperRejected = isLeft eTamper
  eOptWr <- saveAtomic store "options.json" 2 "dino_lancer_v" 0 opts
  let optionsSaved = isRight eOptWr

  -- 3. In-game `DebugConsoleOverlay` wired to `EngineCommand`/`EngineQuery`
  let w0 = emptySimWorld defaultSimConfig
      c0 = toggleConsole newDebugConsole
      (r1, c1, w1) = executeConsoleLine "spawn hero 0.0 0.0 0.0" c0 w0
      (r2, c2, w2) = executeConsoleLine "tuning combat parry_window_ticks 9" c1 w1
      (r3, c3, w3) = executeConsoleLine "entities" c2 w2
      (r4, c4, w4) = executeConsoleLine "world" c3 w3
      (r5, c5, _) = executeConsoleLine "query {\"tag\":\"ListEntities\"}" c4 w4
      (uiQuads, uiLabels) = renderConsoleUiCommands 640 360 c5
      consoleOk =
        r1.cerOk
          && r2.cerOk
          && r3.cerOk
          && r4.cerOk
          && r5.cerOk
          && length (orderedEntities w4) == 1
          && length uiQuads >= 2
          && length uiLabels >= 2

  -- 4. 120-frame multithreaded Vulkan 1.3 `PipelinedTwoFrameRing`
  shPair <-
    loadGraphicsShaderPair "static_pbr" mSpirv root
      >>= either (\e -> TIO.putStrLn e >> exitFailure) pure
  let rCfg = RendererConfig "phase9c-ring" 320 180 True True
      initRend = do
        eCtx <- createVkContext rCfg [] False
        case eCtx of
          Left err -> pure (Left err)
          Right ctx -> Right <$> createOffscreenRenderer ctx 320 180 shPair proceduralUnitCube
      renderPkt rend pkt = do
        (res, _) <- renderOffscreenFrameRgba rend pkt
        pure (Right res.ofrTelemetry.ortGpuFrameMs)
      readTel rend = do
        vc <- readValidationCounters rend.vorCtx
        pure (fromIntegral vc.vcErrors, fromIntegral vc.vcWarnings, rend.vorCtx.vcDeviceName)
      shutdownRend rend = do
        let ctx = rend.vorCtx
        destroyOffscreenRenderer rend
        destroyVkContext ctx
  eRing <-
    runPipelinedTwoFrameRing 120 5000000 initRend renderPkt readTel shutdownRend (pure . mkRingPacket)
  ringRep <- case eRing of
    Left err -> TIO.putStrLn ("ERROR in PipelinedTwoFrameRing: " <> err) >> exitFailure
    Right r -> pure r

  let ok =
        cuesFired == 2
          && sawCut
          && blockedOk
          && handedOver
          && ep01Ok
          && saveV1UnknownEnum
          && saveV3Preserved
          && saveChecksumOk
          && saveTamperRejected
          && optionsTolerant
          && optionsSaved
          && consoleOk
          && ringRep.prrFramesRendered == 120
          && ringRep.prrTicksSimulated == 120
          && ringRep.prrDeadlocks == 0
          && ringRep.prrVvlErrors == 0
          && ringRep.prrVvlWarnings == 0
      report =
        object
          [ "ok" .= ok
          , "scenario_cues_fired" .= cuesFired
          , "scenario_saw_hard_cut" .= sawCut
          , "scenario_input_blocked_during_cutscene" .= blockedOk
          , "scenario_handover_to_gameplay" .= handedOver
          , "ep01_scenario_ok" .= ep01Ok
          , "save_v1_unknown_enum_handled" .= saveV1UnknownEnum
          , "save_v3_unknown_fields_preserved" .= saveV3Preserved
          , "save_checksum_roundtrip_verified" .= saveChecksumOk
          , "save_tamper_rejected" .= saveTamperRejected
          , "options_tolerant_verified" .= optionsTolerant
          , "console_commands_verified" .= consoleOk
          , "console_ui_quads" .= length uiQuads
          , "console_ui_labels" .= length uiLabels
          , "ring_frames_rendered" .= ringRep.prrFramesRendered
          , "ring_ticks_simulated" .= ringRep.prrTicksSimulated
          , "ring_packets_submitted" .= ringRep.prrPacketsSubmitted
          , "ring_deadlocks" .= ringRep.prrDeadlocks
          , "ring_avg_gpu_ms" .= ringRep.prrAvgGpuMs
          , "ring_device_name" .= ringRep.prrDeviceName
          , "vvl_errors" .= ringRep.prrVvlErrors
          , "vvl_warnings" .= ringRep.prrVvlWarnings
          ]
      jsonBytes = encodePretty report
  BL.writeFile (outDir </> "phase9c_verify.json") jsonBytes
  BL8.putStrLn jsonBytes
  unless ok exitFailure
