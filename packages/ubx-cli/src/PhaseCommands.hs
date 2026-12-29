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
import UltraVerifyCmd (runUltraVerify)

data PhaseCommand
  = CmdPhase7aVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7bVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7cVerify !FilePath !FilePath !(Maybe FilePath)
  | CmdPhase7dVerify !FilePath !FilePath !(Maybe FilePath)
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
      "ultra-verify"
      "Verify StoneAge Ultra 13-stage FullGraphicsRuntime (14 A/B SSIM toggles, Hi-Z, Dual-Res, AOVs, VVL 0/0)"
      CmdUltraVerify

runPhaseCommand :: PhaseCommand -> IO ()
runPhaseCommand (CmdPhase7aVerify root outDir mSpirv) = runPhase7aVerify root outDir mSpirv
runPhaseCommand (CmdPhase7bVerify root outDir mSpirv) = runPhase7bVerify root outDir mSpirv
runPhaseCommand (CmdPhase7cVerify root outDir mSpirv) = runPhase7cVerify root outDir mSpirv
runPhaseCommand (CmdPhase7dVerify root outDir mSpirv) = runPhase7dVerify root outDir mSpirv
runPhaseCommand (CmdUltraVerify root outDir mSpirv) = runUltraVerify root outDir mSpirv
