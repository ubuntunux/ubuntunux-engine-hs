-- | `ubx-cli phase9a-verify`: `50 agents x 20,000 ticks` deterministic twin-run across
-- `TacticalFsm`, `AiProfile`, `PlayPatternTracker`, `NavAgent`, `WeightedSpawnDirector`,
-- `ActionTimeline`, `InputBufferQueue`, `StatModifierStack`, and `OrbitCameraRig`.
module Phase9aCmd
  ( runPhase9aVerify
  )
where

import Control.Monad (forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector.Mutable qualified as MV
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Ubx.Core.Ids (blake3Hex, mkHandle)
import Ubx.Core.Math (Aabb (..), Vec3 (..), canonicalizeFloat, mkRng, v3Zero)
import Ubx.Core.Schema (schemaDocument)
import Ubx.Sim.Kits

buildActionDefs :: Map T.Text ActionTimelineDef
buildActionDefs =
  Map.fromList
    [
      ( "slash"
      , ActionTimelineDef
          "slash"
          4
          4
          8
          [ActionCancelWindow 6 12 ["dodge"]]
          12.0
          0
      )
    ,
      ( "dodge"
      , ActionTimelineDef "dodge" 2 6 4 [] 14.0 4
      )
    ]

data SwarmResult = SwarmResult
  { srHash :: !T.Text
  , srTransitions :: !Word64
  , srCancelOk :: !Bool
  , srModExpired :: !Bool
  , srCamClamped :: !Bool
  , srCamShaked :: !Bool
  , srStuckOk :: !Bool
  , srSpawnedTotal :: !Int
  }

runSwarmSim :: Int -> Int -> Word64 -> SwarmResult
runSwarmSim agents ticks seed = runST $ do
  let dt = 1.0 / 60.0 :: Float
      hf = mkFlatHeightField 17 17 1.5 0.0
      nav = bakeNavGridFromHeightField hf 45.0
      flow = computeFlowField nav v3Zero
      profile = defaultSkirmisherProfile
      director = mkWeightedSpawnDirector defaultSkirmishSpawnPool
      actionDefs = buildActionDefs
      tracker =
        foldl'
          (\tr i -> observePlayPattern (if i < (6 :: Int) then "heavy_attack" else "dodge") tr)
          emptyPlayPatternTracker
          [0 .. 7]
      camBvh =
        buildSahBvh
          [CollisionVolume (mkHandle 1 1) (Aabb (Vec3 (-4) 0 (-3.5)) (Vec3 4 4 (-2.5))) layerCameraCollision]
      slashDef = case Map.lookup "slash" actionDefs of
        Just d -> d
        Nothing -> ActionTimelineDef "slash" 4 4 8 [] 12.0 0

  rngRef <- newSTRef (mkRng seed)
  tlRef <- newSTRef emptyActionTimelineState
  bufRef <- newSTRef (mkInputBufferQueue 10)
  let stats0 =
        addStatModifier
          (StatModifier "rally_buff" "damage" ModMul 0.2 (Just 120))
          (setStatBase "damage" 100.0 emptyStatModifierStack)
  statsRef <- newSTRef stats0
  let rig0 =
        addCameraTrauma 0.75 $
          setCameraLock CamHardLock (Just (Vec3 0.0 1.2 6.0)) (mkOrbitCameraRig defaultOrbitCameraRigConfig)
  rigRef <- newSTRef rig0
  camClampedRef <- newSTRef False
  camShakedRef <- newSTRef False
  spawnedRef <- newSTRef (0 :: Int)

  fsms <- MV.replicate agents defaultTacticalFsm
  navs <- MV.new agents
  forM_ [0 .. agents - 1] $ \i -> do
    let ang = (fromIntegral i / fromIntegral agents) * (2.0 * pi) :: Float
        pos = Vec3 (cos ang * 6.0) 0.0 (sin ang * 6.0)
        ag0 = mkNavAgent pos defaultNavAgentConfig
        ag1 = if i == 0 then snd (setNavDestination nav (Vec3 4.0 0.0 4.0) ag0) else ag0
    MV.write navs i ag1

  forM_ [0 .. ticks - 1] $ \t -> do
    let t64 = fromIntegral t :: Word64
    when (t `mod` 4000 == 0) $ do
      rng <- readSTRef rngRef
      let threat = max 0.0 (min 1.0 (fromIntegral t / fromIntegral ticks))
          (wave, rng') = spawnWeightedWave director threat Map.empty rng
      writeSTRef rngRef rng'
      modifySTRef' spawnedRef (+ length wave)
    when (t == 10) $ do
      tl <- readSTRef tlRef
      let (_, !tl') = tryStartOrCancelAction slashDef t64 tl
      writeSTRef tlRef tl'
      modifySTRef' bufRef (pushBufferedInput "dodge" (t64 + 2) 10)
    buf <- readSTRef bufRef
    tl <- readSTRef tlRef
    let (_, !buf1, !tl1) = consumeBufferedAction actionDefs t64 buf tl
        (_, !tl2) = stepActionTimelineTick tl1
    writeSTRef bufRef buf1
    writeSTRef tlRef tl2
    modifySTRef' statsRef stepStatModifierTick
    when (t < 60) $ do
      rig <- readSTRef rigRef
      rng <- readSTRef rngRef
      let (out, !rig', !rng') = stepOrbitCameraRig (Vec3 0.0 1.5 0.0) (0.01, 0.0) camBvh rng dt rig
      writeSTRef rigRef rig'
      writeSTRef rngRef rng'
      when out.ocroCollisionClamped (writeSTRef camClampedRef True)
      when (abs out.ocroRollRad > 1e-4) (writeSTRef camShakedRef True)
    forM_ [0 .. agents - 1] $ \i -> do
      let dist = 2.0 + fromIntegral ((t + i * 13) `mod` 100) * 0.05
          hp = 0.3 + fromIntegral ((t + i * 7) `mod` 70) * 0.01
          obs = TacticalObservation dist hp 0.85 (t `mod` 31 == 0) 2
      fsm <- MV.read fsms i
      rng <- readSTRef rngRef
      let (_, _, !fsm', !rng') = decideTacticalFsm profile obs (Just tracker) rng fsm
      MV.write fsms i fsm'
      writeSTRef rngRef rng'
      let nbIdx = (i + 1) `mod` agents
      nb <- MV.read navs nbIdx
      ag <- MV.read navs i
      let (_, !ag') = stepNavAgentSteer [nb.nasPosition] (Just flow) nav dt ag
      MV.write navs i ag'

  -- Stuck recovery probe.
  let (_, probe0) =
        setNavDestination nav (Vec3 4.0 0.0 4.0) (mkNavAgent (Vec3 (-4.0) 0.0 (-4.0)) defaultNavAgentConfig)
      freezePos = probe0.nasPosition
      probeStep p _ = snd (stepNavAgentSteer [] Nothing nav dt (p {nasPosition = freezePos}))
      probeF = foldl' probeStep probe0 [0 :: Int .. 23]

  tlF <- readSTRef tlRef
  statsF <- readSTRef statsRef
  camClamped <- readSTRef camClampedRef
  camShaked <- readSTRef camShakedRef
  spawnedTotal <- readSTRef spawnedRef

  transRef <- newSTRef (0 :: Word64)
  bldrRef <- newSTRef mempty
  let f32 = BB.floatLE . canonicalizeFloat
  forM_ [0 .. agents - 1] $ \i -> do
    f <- MV.read fsms i
    a <- MV.read navs i
    let Vec3 ax ay az = a.nasPosition
    modifySTRef' transRef (+ fromIntegral f.tfTransitions)
    modifySTRef'
      bldrRef
      ( <>
          BB.word8 (fromIntegral (fromEnum f.tfState))
            <> BB.word32LE f.tfTransitions
            <> f32 ax
            <> f32 ay
            <> f32 az
      )
  totalTrans <- readSTRef transRef
  bldr <- readSTRef bldrRef
  let finalBytes =
        BL.toStrict . BB.toLazyByteString $
          bldr <> BB.word32LE tlF.atsCancelCount <> BB.word32LE statsF.smsExpiredCount
  pure
    SwarmResult
      { srHash = blake3Hex finalBytes
      , srTransitions = totalTrans
      , srCancelOk = tlF.atsCancelCount >= 1
      , srModExpired = statsF.smsExpiredCount >= 1
      , srCamClamped = camClamped
      , srCamShaked = camShaked
      , srStuckOk = probeF.nasRecoveryCount >= 1
      , srSpawnedTotal = spawnedTotal
      }

failMsg :: T.Text -> IO a
failMsg msg = TIO.putStrLn ("PHASE 9-A FAIL: " <> msg) >> exitFailure

runPhase9aVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase9aVerify _projectRoot outDir _mSpirv = do
  createDirectoryIfMissing True outDir
  let agents = 50
      ticks = 20000
      resA = runSwarmSim agents ticks 20261229
      resB = runSwarmSim agents ticks 20261229
      twinOk = resA.srHash == resB.srHash
      atlasPath = outDir </> "phase9a_atlas_tables.json"
      atlasJson =
        object
          [ "ai_profile" .= defaultSkirmisherProfile
          , "spawn_config" .= defaultSkirmishSpawnPool
          , "action_defs" .= Map.elems buildActionDefs
          , "camera_config" .= defaultOrbitCameraRigConfig
          , "schemas"
              .= object
                [ "AiProfile" .= schemaDocument @AiProfile "AiProfile"
                , "SpawnDirectorConfig" .= schemaDocument @SpawnDirectorConfig "SpawnDirectorConfig"
                , "ActionTimelineDef" .= schemaDocument @ActionTimelineDef "ActionTimelineDef"
                , "OrbitCameraRigConfig" .= schemaDocument @OrbitCameraRigConfig "OrbitCameraRigConfig"
                ]
          ]
  BL.writeFile atlasPath (encodePretty atlasJson <> "\n")
  let ok =
        twinOk
          && resA.srCancelOk
          && resA.srModExpired
          && resA.srCamClamped
          && resA.srCamShaked
          && resA.srStuckOk
          && resA.srSpawnedTotal > 0
      report =
        object
          [ "ok" .= ok
          , "agents" .= agents
          , "ticks" .= ticks
          , "agent_ticks_total" .= (fromIntegral agents * fromIntegral ticks :: Word64)
          , "twin_hashes_match" .= twinOk
          , "state_hash_blake3" .= resA.srHash
          , "fsm_transitions" .= resA.srTransitions
          , "action_cancel_succeeded" .= resA.srCancelOk
          , "stat_modifier_expired" .= resA.srModExpired
          , "camera_collision_clamped" .= resA.srCamClamped
          , "camera_shake_applied" .= resA.srCamShaked
          , "nav_stuck_recoveries_tested" .= resA.srStuckOk
          , "spawned_wave_total" .= resA.srSpawnedTotal
          , "atlas_tables_json" .= atlasPath
          ]
      jsonBytes = encodePretty report <> "\n"
  BL.writeFile (outDir </> "phase9a_report.json") jsonBytes
  BL8.putStr jsonBytes
  unless ok $ failMsg "one or more Phase 9-A assertions failed"
