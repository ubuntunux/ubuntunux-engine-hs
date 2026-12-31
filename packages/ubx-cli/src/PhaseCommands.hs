-- | Central dispatcher for `Phase 7-A ~ Phase 9-C` verification CLI commands.
-- Keeps `ubx-cli/src/Main.hs` well below 600 LOC.
module PhaseCommands
  ( PhaseCommand (..)
  , phaseCmdParser
  , runPhaseCommand
  )
where

import Options.Applicative
import Phase7aCmd (runPhase7aVerify)
import Phase7bCmd (runPhase7bVerify)
import Phase7cCmd (runPhase7cVerify)
import Phase7dCmd (runPhase7dVerify)
import Phase7eCmd (runPhase7eVerify)
import Phase7fCmd (runPhase7fVerify)
import Phase8aCmd (runPhase8aVerify)
import Phase8bCmd (runPhase8bVerify)
import Phase8cCmd (runPhase8cVerify)
import Phase9aCmd (runPhase9aVerify)
import Phase9bCmd (runPhase9bVerify)
import Phase9cCmd (runPhase9cVerify)
import UltraVerifyCmd (runUltraVerify)

data PhaseCommand
  = CmdPhase7aVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7bVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7cVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7dVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7eVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7fVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase8aVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase8bVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase8cVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase9aVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase9bVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase9cVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdUltraVerify !FilePath !FilePath !(Maybe FilePath)

mkVerifyOpts ::
  String ->
  String ->
  (FilePath -> FilePath -> Maybe FilePath -> PhaseCommand) ->
  Mod CommandFields PhaseCommand
mkVerifyOpts name desc ctor =
  command
    name
    ( info
        ( ctor
            <$> strOption (long "project-root" <> value ".")
            <*> strOption (long "out-dir" <> value ("tmp/latest/" <> name))
            <*> optional (strOption (long "spirv-dir"))
        )
        (progDesc desc)
    )

phaseCmdParser :: Mod CommandFields PhaseCommand
phaseCmdParser =
  mkVerifyOpts
    "phase7a-verify"
    "Verify Phase 7-A Dual-Res RenderGraph, Dedicated Transfer Queue, Aliasing, & AOV Inspector"
    CmdPhase7aVerify
    <> mkVerifyOpts
      "phase7b-verify"
      "Verify Phase 7-B 14-shader G-Buffer, Hi-Z Indirect 1024 instances, Bindless, & Stamp gate"
      CmdPhase7bVerify
    <> mkVerifyOpts
      "phase7c-verify"
      "Verify Phase 7-C Decals, CSM/DPSM, GTAO/SSR/SSGI, Dynamic IBL, & 128-Light Deferred PBR"
      CmdPhase7cVerify
    <> mkVerifyOpts
      "phase7d-verify"
      "Verify Phase 7-D Bruneton Atmosphere, 3D Froxel Fog, FFT Ocean, Water/Waterfall, & Stylized FX"
      CmdPhase7dVerify
    <> mkVerifyOpts
      "phase7e-verify"
      "Verify Phase 7-E TAAU+RCAS, Modular Post-FX, 32^3 LUT, Tokusatsu Film F1, & Flash Clamp F3"
      CmdPhase7eVerify
    <> mkVerifyOpts
      "phase7f-verify"
      "Verify Phase 7-F 1.0x native Korean HUD/DebugWire overlay & SceneLoader VFS hot reload"
      CmdPhase7fVerify
    <> mkVerifyOpts
      "phase8a-verify"
      "Verify Phase 8-A headless Blender rig, glTF skinned/tangent decoder, split clips, & scene round-trip"
      CmdPhase8aVerify
    <> mkVerifyOpts
      "phase8b-verify"
      "Verify Phase 8-B 10k-tick deterministic Ubx.Sim.Kits.Anim twin-run & 4x3 skeletal filmstrip"
      CmdPhase8bVerify
    <> mkVerifyOpts
      "phase8c-verify"
      "Verify Phase 8-C SAH BVH, KinematicCharacterMotor, swept HitQuery, PBD ragdoll, & DebugWire"
      CmdPhase8cVerify
    <> mkVerifyOpts
      "phase9a-verify"
      "Verify Phase 9-A 50x20k-tick deterministic TacticalFsm, NavAgent, ActionTimeline, StatModifier, & OrbitCameraRig"
      CmdPhase9aVerify
    <> mkVerifyOpts
      "phase9b-verify"
      "Verify Phase 9-B GPU ParticlesFx/ribbons, AudioDevice, InputAggregator, UiCore click, & L10n EN/KO"
      CmdPhase9bVerify
    <> mkVerifyOpts
      "phase9c-verify"
      "Verify Phase 9-C ScenarioPlayer v2, tolerant PersistenceStore, DebugConsoleOverlay, & 120f PipelinedTwoFrameRing"
      CmdPhase9cVerify
    <> mkVerifyOpts
      "ultra-verify"
      "Verify StoneAge Ultra 13-stage FullGraphicsRuntime (14 A/B SSIM toggles, Hi-Z, Dual-Res, AOVs, VVL 0/0)"
      CmdUltraVerify

runPhaseCommand :: PhaseCommand -> IO ()
runPhaseCommand (CmdPhase7aVerify root outDir mSpirv) = runPhase7aVerify root outDir mSpirv
runPhaseCommand (CmdPhase7bVerify root outDir mSpirv) = runPhase7bVerify root outDir mSpirv
runPhaseCommand (CmdPhase7cVerify root outDir mSpirv) = runPhase7cVerify root outDir mSpirv
runPhaseCommand (CmdPhase7dVerify root outDir mSpirv) = runPhase7dVerify root outDir mSpirv
runPhaseCommand (CmdPhase7eVerify root outDir mSpirv) = runPhase7eVerify root outDir mSpirv
runPhaseCommand (CmdPhase7fVerify root outDir mSpirv) = runPhase7fVerify root outDir mSpirv
runPhaseCommand (CmdPhase8aVerify root outDir mSpirv) = runPhase8aVerify root outDir mSpirv
runPhaseCommand (CmdPhase8bVerify root outDir mSpirv) = runPhase8bVerify root outDir mSpirv
runPhaseCommand (CmdPhase8cVerify root outDir mSpirv) = runPhase8cVerify root outDir mSpirv
runPhaseCommand (CmdPhase9aVerify root outDir mSpirv) = runPhase9aVerify root outDir mSpirv
runPhaseCommand (CmdPhase9bVerify root outDir mSpirv) = runPhase9bVerify root outDir mSpirv
runPhaseCommand (CmdPhase9cVerify root outDir mSpirv) = runPhase9cVerify root outDir mSpirv
runPhaseCommand (CmdUltraVerify root outDir mSpirv) = runUltraVerify root outDir mSpirv
