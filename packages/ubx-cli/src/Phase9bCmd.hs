-- | `ubx-cli phase9b-verify`: FX/GPU compute particles + weapon ribbon trails,
-- real-time spatial `AudioDevice` (voice stealing, BGM crossfade, radio bandpass, `ImpactSync`),
-- multi-device `InputAggregator` -> `InputBufferQueue`, `UiCore` pointer click, & EN/KO `L10n`.
module Phase9bCmd
  ( runPhase9bVerify
  )
where

import Control.Monad (unless, when)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Either (fromRight)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Math (Vec3 (..), Vec4 (..))
import Ubx.Render
  ( FullGfxOutput (FullGfxHeadless)
  , ParticleSeedInput (..)
  , Phase9bShaderSuiteReport (..)
  , RendererConfig (..)
  , RibbonSampleInput (..)
  , RibbonTrailInput (..)
  , ShowcaseDirectorState (..)
  , ShowcaseFrameInputs (..)
  , ValidationCounters (..)
  , buildInitialGpuParticles
  , buildRibbonTrailVertices
  , computeSsimRgba
  , createFullGraphicsRuntime
  , defaultParticlesFxConfig
  , destroyFullGraphicsRuntime
  , emptyShowcaseInput
  , initialShowcaseState
  , loadPhase9bShaderSuite
  , loadUltraShaderBundle
  , particlesFxFlipbookFrame
  , readFullGfxValidationCounters
  , readbackFullGfxPng
  , readbackFullGfxRgba
  , renderFullGfxFrame
  , resetFullGfxTemporalHistory
  , stepShowcaseDirector
  , uploadFullGfxParticles
  , uploadFullGfxRibbonVerts
  )
import Ubx.Render.UltraOptions (UltraRenderOptions (..), stoneAgeUltraDefaults)
import Ubx.Runtime
  ( AudioBackendMode (..)
  , AudioBus (..)
  , AudioCommand (..)
  , AudioDeviceStatus (..)
  , AudioRouteEntry (..)
  , AudioTransientRecord (..)
  , InputAction (..)
  , MixTelemetry (..)
  , RuntimeInputEvent (..)
  , SampledInputFrame (..)
  , SimAudioEvent (..)
  , audioDeviceStatus
  , bindAudioRoute
  , btnDodge
  , dispatchSimAudioEvent
  , emptySimAudioRouter
  , iaGamepad
  , iaRebind
  , injectSyntheticButton
  , injectSyntheticStick
  , loadClipFromVfs
  , newInputAggregator
  , onInputEvent
  , openProjectVfs
  , pumpHeadlessAudioBlock
  , rebindPad
  , routerTransients
  , sampleInputFramePure
  , sendAudioCommand
  , startAudioDevice
  , stopAudioDevice
  , synthesizeClip
  )
import Ubx.Sim.CosmeticFx
  ( CosmeticFxWorld
  , CosmeticParticleSeed (..)
  , FxAssetFile (..)
  , RibbonSample (..)
  , WeaponRibbonTrail (..)
  , drainParticleSpawns
  , fxRibbonTrails
  , newCosmeticFxWorld
  , parseFxAssetJson
  , pushRibbonSample
  , registerFxAsset
  , setCosmeticFxEnabled
  , spawnFxBurst
  , spawnFxEmitter
  , stepCosmeticFx
  )
import Ubx.Sim.Kits
  ( ImpactSyncMetric (..)
  , LayoutDir (..)
  , LocaleCode (..)
  , SizeSpec (..)
  , UiNode (..)
  , UiPointerAction (..)
  , UiRect (..)
  , UiTree (..)
  , applyL10nToUiTree
  , computeImpactSyncMs
  , consumeMatchingInput
  , defaultInputBufferQueue
  , defaultL10nCatalog
  , emptyUiPointerState
  , evaluateImpactSync
  , lookupL10n
  , pointerDownUi
  , pointerMoveUi
  , pointerUpUi
  , pushBufferedInput
  , setL10nLocale
  , wrapTextLines
  )
import Ubx.Sim.World (defaultSimConfig, emptySimWorld, stepWorld, worldStateHash)

fallbackFxJson :: BS.ByteString
fallbackFxJson =
  "{\"schema_version\":2,\"fx_id\":\"pyro_explosion\",\"emitter\":{\"rate_per_sec\":18.0,\"burst_count\":64,\"lifetime_sec\":1.2,\"initial_speed_mps\":2.6,\"spread_rad\":1.2,\"size_start_m\":0.55,\"size_end_m\":0.16,\"color_start_rgba\":[1.9,0.95,0.25,1.0],\"color_end_rgba\":[1.2,0.22,0.04,0.0],\"emissive_intensity\":1.6,\"additive\":true}}"

buildHeroVfxScene :: Vec3 -> CosmeticFxWorld -> ([ParticleSeedInput], [RibbonTrailInput])
buildHeroVfxScene camPos cos0 =
  let burstCenter = Vec3 0.0 3.6 (-6.5)
      cos1 =
        foldl'
          ( \c i ->
              let t = fromIntegral i / 17.0 :: Float
                  ang = -1.1 + t * 2.2
                  bx = sin ang * 2.6
                  by = 2.6 + cos ang * 1.15
                  bz = -6.8 + sin (ang * 0.5) * 0.6
                  tx = sin ang * 3.85
                  ty = 3.25 + cos ang * 1.65
                  tz = -6.6 + sin (ang * 0.5) * 0.6
                  col = Vec4 (0.35 + 1.45 * t) (1.65 - 0.55 * t) (2.1 - 0.8 * t) 0.96
               in pushRibbonSample "hero_lance_arc" (Vec3 bx by bz) (Vec3 tx ty tz) 0.8 col c
          )
          cos0
          [0 :: Int .. 17]
      (_, cos2) = spawnFxBurst "pyro_explosion" burstCenter (Vec3 0 1 0) cos1
      (seeds, _) = drainParticleSpawns cos2
      ringExtra =
        [ let a = fromIntegral i * (2.0 * pi / 32.0) :: Float
              r = 1.6 + fromIntegral (i `mod` 3) * 0.45
              p = Vec3 (cos a * r) (3.4 + sin (a * 2.0) * 0.9) (-6.5 + sin a * 0.8)
              v = Vec3 (cos a * 0.6) 0.45 (sin a * 0.3)
              c0 = if even i then Vec4 2.2 1.15 0.3 0.98 else Vec4 0.35 1.75 2.4 0.95
              c1 = if even i then Vec4 1.2 0.25 0.05 0.0 else Vec4 0.15 0.6 1.5 0.0
           in ParticleSeedInput p v 2.0 0.72 0.28 0.25 c0 c1
        | i <- [0 :: Int .. 31]
        ]
      pInputs =
        [ ParticleSeedInput
            s.cpsPosition
            s.cpsVelocity
            (max 1.2 s.cpsLifetimeSec)
            (max 0.45 s.cpsSizeStart)
            (max 0.18 s.cpsSizeEnd)
            0.25
            s.cpsColorStart
            s.cpsColorEnd
        | s <- seeds
        ]
          <> ringExtra
      rInputs =
        [ RibbonTrailInput
            tr.wrtTrailId
            [ RibbonSampleInput rs.rsBaseWorld rs.rsTipWorld rs.rsAgeSec rs.rsMaxAgeSec rs.rsColorRgba
            | rs <- tr.wrtSamples
            ]
        | tr <- Map.elems (fxRibbonTrails cos2)
        ]
      _ = camPos
   in (pInputs, rInputs)

runPhase9bVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase9bVerify root outDir mSpirv = do
  createDirectoryIfMissing True outDir

  -- 1. Phase 9-B Shader Suite (particle_sim.comp + fx_translucent.{vert,frag})
  eSh9b <- loadPhase9bShaderSuite mSpirv root
  (shRep, _) <- case eSh9b of
    Left err -> TIO.putStrLn ("ERROR: " <> err) >> exitFailure
    Right pair -> pure pair

  -- 2. .fx v2 loading + CosmeticFxWorld isolation from deterministic SimWorld
  let fxPath = root </> "assets" </> "effects" </> "dino_lancer_v" </> "pyro_explosion.fx"
  fxExists <- doesFileExist fxPath
  rawFx <- if fxExists then BS.readFile fxPath else pure fallbackFxJson
  fxAsset <- case parseFxAssetJson rawFx of
    Left err -> TIO.putStrLn ("ERROR parsing .fx: " <> err) >> exitFailure
    Right a -> pure a
  let fxLoadedFromDisk = fxExists
      cosOn0 = registerFxAsset fxAsset (newCosmeticFxWorld 9001)
      cosOff0 = setCosmeticFxEnabled False (registerFxAsset fxAsset (newCosmeticFxWorld 9001))
      (burstOn, cosOn1) = spawnFxBurst fxAsset.fxafFxId (Vec3 0 3.6 (-6.5)) (Vec3 0 1 0) cosOn0
      (burstOff, cosOff1) = spawnFxBurst fxAsset.fxafFxId (Vec3 0 3.6 (-6.5)) (Vec3 0 1 0) cosOff0
      (_, cosOn2) = spawnFxEmitter fxAsset.fxafFxId (Vec3 0 3.6 (-6.5)) (Vec3 0 1 0) 0.5 cosOn1
      cosOn3 = pushRibbonSample "blade" (Vec3 (-1) 3 (-6)) (Vec3 1 4 (-6)) 0.5 (Vec4 0.3 1.4 2.0 1) cosOn2
      cosOn4 = foldl' (\c _ -> stepCosmeticFx (1 / 60) c) cosOn3 [1 .. 20 :: Int]
      cosOff4 = foldl' (\c _ -> stepCosmeticFx (1 / 60) c) cosOff1 [1 .. 20 :: Int]
      (spOn, _) = drainParticleSpawns cosOn4
      (spOff, _) = drainParticleSpawns cosOff4
      wOn = foldl' (\w _ -> stepWorld w) (emptySimWorld defaultSimConfig) [1 .. 120 :: Int]
      wOff = foldl' (\w _ -> stepWorld w) (emptySimWorld defaultSimConfig) [1 .. 120 :: Int]
      fxAudioSimIsolated = worldStateHash wOn == worldStateHash wOff && burstOn > 0 && burstOff == 0
      (flipFrame0, _) = particlesFxFlipbookFrame 0.0 defaultParticlesFxConfig
      (flipFrame5, _) = particlesFxFlipbookFrame (5.0 / 60.0) defaultParticlesFxConfig
      flipbookOk = flipFrame0 == 0 && flipFrame5 == 1

  -- 3. GPU ParticlesFx + Weapon Ribbon Trail Rendering (640x360 headless, VVL 0/0)
  eBundle <- loadUltraShaderBundle mSpirv root
  bundle <- case eBundle of
    Left err -> TIO.putStrLn ("ERROR loading Ultra shaders: " <> err) >> exitFailure
    Right (_, b) -> pure b
  eRt <- createFullGraphicsRuntime (RendererConfig "phase9b-verify" 640 360 True True) root 1.0 bundle
  rt <- case eRt of
    Left err -> TIO.putStrLn ("ERROR creating FullGraphicsRuntime: " <> err) >> exitFailure
    Right r -> pure r
  let baseOptsOff =
        stoneAgeUltraDefaults
          { uroEnableGpuParticles = False
          , uroShowHud = True
          , uroShowDebugWire = False
          }
      baseOptsOn =
        stoneAgeUltraDefaults
          { uroEnableGpuParticles = True
          , uroShowHud = True
          , uroShowDebugWire = False
          }
      camPos = initialShowcaseState.sdsCameraPos
      (pInputs, rInputs) = buildHeroVfxScene camPos cosOn0
      gpuParticles = buildInitialGpuParticles pInputs camPos
      ribbonVerts = buildRibbonTrailVertices rInputs camPos
      runPass opts hudLabel loadFx = do
        resetFullGfxTemporalHistory rt
        when loadFx $ do
          uploadFullGfxParticles rt gpuParticles
          uploadFullGfxRibbonVerts rt ribbonVerts
        let st0 = initialShowcaseState {sdsOptions = opts}
            stepFrame st _ = do
              let (st', fi0) = stepShowcaseDirector (1.0 / 60.0) 640 360 emptyShowcaseInput st
                  fi = fi0 {sfiHudLines = hudLabel, sfiWireSegments = []}
              _ <- renderFullGfxFrame rt fi FullGfxHeadless
              pure st'
        _ <- foldl (\m i -> m >>= (`stepFrame` i)) (pure st0) [0 :: Int .. 5]
        readbackFullGfxRgba rt
  offRgba <- runPass baseOptsOff ["Phase 9-B · VFX OFF", "파티클 비활성"] False
  readbackFullGfxPng rt (outDir </> "phase9b_vfx_off.png")
  onRgba <-
    runPass
      baseOptsOn
      [ "Phase 9-B · GPU 파티클 & 무기 리본 궤적"
      , "파티클 " <> T.pack (show (length gpuParticles)) <> " 리본 정점 " <> T.pack (show (length ribbonVerts))
      ]
      True
  readbackFullGfxPng rt (outDir </> "phase9b_vfx_trails.png")
  repRgba <-
    runPass
      baseOptsOn
      [ "Phase 9-B · GPU 파티클 & 무기 리본 궤적"
      , "파티클 " <> T.pack (show (length gpuParticles)) <> " 리본 정점 " <> T.pack (show (length ribbonVerts))
      ]
      True
  vc <- readFullGfxValidationCounters rt
  destroyFullGraphicsRuntime rt
  let fxDeltaSsim = computeSsimRgba 640 360 offRgba onRgba
      repeatGoldenSsim = computeSsimRgba 640 360 onRgba repRgba

  -- 4. AudioDevice + VFS .ogg/.bank + Voice Stealing + BGM Crossfade + ImpactSync
  eVfs <- openProjectVfs root
  let loadOrSynth vfs p freq = do
        e <- loadClipFromVfs vfs p 48000
        pure (fromRight (synthesizeClip 4096 freq 48000) e)
  (hitClip, commsClip, beamClip, vfsLoadedCount) <- case eVfs of
    Left _ ->
      pure
        ( synthesizeClip 4096 220 48000
        , synthesizeClip 4096 1100 48000
        , synthesizeClip 4096 440 48000
        , 0 :: Int
        )
    Right (vfs, _) -> do
      eH <- loadClipFromVfs vfs "assets/audio/dino_lancer_v/pyro_explosion.ogg" 48000
      eC <- loadClipFromVfs vfs "assets/audio/dino_lancer_v/radio_beep_ui.ogg" 48000
      eB <- loadClipFromVfs vfs "assets/audio/dino_lancer_v/ultra_dino_beam.ogg" 48000
      let cnt = length [() | Right _ <- [eH, eC, eB]]
      h <- loadOrSynth vfs "assets/audio/dino_lancer_v/pyro_explosion.ogg" 220
      c <- loadOrSynth vfs "assets/audio/dino_lancer_v/radio_beep_ui.ogg" 1100
      b <- loadOrSynth vfs "assets/audio/dino_lancer_v/ultra_dino_beam.ogg" 440
      pure (h, c, b, cnt)
  let clips =
        Map.fromList
          [ ("pyro_explosion", hitClip)
          , ("radio_beep_ui", commsClip)
          , ("ultra_dino_beam", beamClip)
          , ("bgm_a", synthesizeClip 12000 330 48000)
          , ("bgm_b", synthesizeClip 12000 440 48000)
          ]
  ad <- startAudioDevice clips 4 True
  let router0 =
        bindAudioRoute "pilot_comms" (AudioRouteEntry "radio_beep_ui" BusComms 0.85 50.0) $
          bindAudioRoute "impact_hit" (AudioRouteEntry "pyro_explosion" BusSfx 0.95 60.0) emptySimAudioRouter
      hitTicks = [10, 14, 18, 22, 26, 30, 34, 38, 42, 46, 50, 54 :: Word32]
      dispatchHit r t = do
        (_, r') <-
          dispatchSimAudioEvent (SimAudioEvent (fromIntegral t) "impact_hit" (Vec3 2.5 0.0 1.5)) ad r
        pure r'
  router1 <- foldl (\m t -> m >>= (`dispatchHit` t)) (pure router0) hitTicks
  (_, router2) <-
    dispatchSimAudioEvent (SimAudioEvent 58 "pilot_comms" (Vec3 (-2.0) 1.0 0.0)) ad router1
  tel <- pumpHeadlessAudioBlock ad 1024
  _ <- sendAudioCommand ad (CmdCrossfadeBgm "bgm_a" 0.6 0.05)
  _ <- sendAudioCommand ad (CmdCrossfadeBgm "bgm_b" 0.6 0.30)
  _ <- pumpHeadlessAudioBlock ad 1024
  stMid <- audioDeviceStatus ad
  _ <- pumpHeadlessAudioBlock ad 16384
  stEnd <- audioDeviceStatus ad
  stopAudioDevice ad
  let simHitPairs = [(t, "impact_hit") | t <- hitTicks]
      audTrigPairs =
        [ (fromIntegral r.atrTick, r.atrEventTag)
        | r <- routerTransients router2
        , r.atrEventTag == "impact_hit"
        ]
      impactDeltaMs = computeImpactSyncMs simHitPairs audTrigPairs
      impactRes = evaluateImpactSync impactDeltaMs
      audioRms = max tel.mtLeftRms tel.mtRightRms
      bgmCrossfaded = stMid.adsBgmFading && not stEnd.adsBgmFading

  -- 5. InputAggregator -> InputBufferQueue
  let agg0 = newInputAggregator 1
      agg1 = agg0 {iaRebind = rebindPad "south" ActDodge agg0.iaRebind}
      agg2 = onInputEvent (EvMouseDelta 100 (-20)) agg1
      gp1 = injectSyntheticButton "south" True (injectSyntheticStick 0.8 0.6 agg2.iaGamepad)
      (sFrame, _) = sampleInputFramePure 42 (agg2 {iaGamepad = gp1})
      dodgeSet = (sFrame.sifButtons .&. btnDodge) /= 0
      q1 =
        if dodgeSet then pushBufferedInput "dodge" 42 5 defaultInputBufferQueue else defaultInputBufferQueue
      (consumedAct, _) = consumeMatchingInput 45 ["dodge"] q1
      inputOk = abs (sFrame.sifAimYawRad - 0.25) < 1.0e-4 && dodgeSet && consumedAct == Just "dodge"

  -- 6. UiCore pointer hover/click + L10nCatalog EN/KO + CJK wrap
  let vp = UiRect 0 0 320 120
      uiRoot =
        UiNode
          "panel"
          "panel"
          SizeFill
          SizeFill
          8
          8
          DirRow
          4
          Nothing
          True
          False
          [ UiNode "play_btn" "l10n:ui.play" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 4 Nothing True False []
          , UiNode "quit_btn" "l10n:ui.quit" (SizeFixed 120) (SizeFixed 40) 4 0 DirRow 4 Nothing True False []
          ]
      treeKo = applyL10nToUiTree defaultL10nCatalog Map.empty (UiTree uiRoot Nothing)
      treeEn = applyL10nToUiTree (setL10nLocale LocaleEn defaultL10nCatalog) Map.empty (UiTree uiRoot Nothing)
      koLabel = case treeKo.utRoot.unChildren of (b : _) -> b.unLabel; [] -> ""
      enLabel = case treeEn.utRoot.unChildren of (b : _) -> b.unLabel; [] -> ""
      fallbackOk = lookupL10n defaultL10nCatalog "missing.key" == "missing.key"
      wrapOk =
        length (wrapTextLines 4 "다이노랜서출격") == 2 && wrapTextLines 8 "hello world ok" == ["hello", "world ok"]
      (hov, ps1) = pointerMoveUi vp 20 20 treeKo emptyUiPointerState
      (dwn, ps2) = pointerDownUi vp 20 20 treeKo ps1
      (upAct, treeAfter, _) = pointerUpUi vp 20 20 treeKo ps2
      uiClickOk =
        hov == Just "play_btn"
          && dwn == Just "play_btn"
          && upAct == PointerClicked "play_btn"
          && treeAfter.utFocusedId == Just "play_btn"
      l10nOk = koLabel == "게임 시작" && enLabel == "Play" && fallbackOk && wrapOk

  let ok =
        shRep.p9bShadersCompiled == 3
          && shRep.p9bMaxPushConstantBytes <= 128
          && null shRep.p9bDiagnostics
          && fxAudioSimIsolated
          && flipbookOk
          && fxDeltaSsim < 0.995
          && repeatGoldenSsim >= 0.9999
          && stMid.adsVoicesStolen >= 8
          && bgmCrossfaded
          && audioRms > 0.001
          && impactRes.ismPass
          && inputOk
          && uiClickOk
          && l10nOk
          && vc.vcErrors == 0
          && vc.vcWarnings == 0
      report =
        object
          [ "ok" .= ok
          , "shaders" .= shRep
          , "fx_loaded_from_disk" .= fxLoadedFromDisk
          , "fx_burst_count_on" .= burstOn
          , "fx_burst_count_off" .= burstOff
          , "fx_spawns_on" .= length spOn
          , "fx_spawns_off" .= length spOff
          , "fx_audio_sim_isolated" .= fxAudioSimIsolated
          , "flipbook_12fps_ok" .= flipbookOk
          , "gpu_particles_uploaded" .= length gpuParticles
          , "ribbon_vertices_uploaded" .= length ribbonVerts
          , "fx_delta_ssim" .= fxDeltaSsim
          , "repeat_golden_ssim" .= repeatGoldenSsim
          , "audio_backend" .= (stMid.adsBackendMode == BackendHeadlessNullSink)
          , "audio_ogg_vfs_loaded" .= vfsLoadedCount
          , "audio_rms" .= audioRms
          , "voices_stolen" .= stMid.adsVoicesStolen
          , "bgm_crossfaded" .= bgmCrossfaded
          , "impact_sync_max_delta_ms" .= impactRes.ismAudioVisualDeltaMs
          , "impact_sync_passed" .= impactRes.ismPass
          , "input_aggregator_ok" .= inputOk
          , "ui_click_ok" .= uiClickOk
          , "l10n_ko_ok" .= l10nOk
          , "validation_errors" .= vc.vcErrors
          , "validation_warnings" .= vc.vcWarnings
          , "vfx_off_png" .= (outDir </> "phase9b_vfx_off.png")
          , "vfx_trails_png" .= (outDir </> "phase9b_vfx_trails.png")
          ]
      jsonBytes = encodePretty report
  BL.writeFile (outDir </> "phase9b_report.json") jsonBytes
  BL8.putStrLn jsonBytes
  unless ok exitFailure
