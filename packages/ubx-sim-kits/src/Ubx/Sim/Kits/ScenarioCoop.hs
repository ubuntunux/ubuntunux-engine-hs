-- | Timeline scenario tracks, 3-player Co-op input slots (`ADR-008`), and
-- `.scenario` v2 `ScenarioPlayer` with Catmull-Rom + hard-cut camera, actor tracks,
-- one-shot cues, and `ControlMode` handover (`Phase 9-C`).
module Ubx.Sim.Kits.ScenarioCoop
  ( CoopPlayerSlot (..)
  , CoopInputBundle (..)
  , TimelineTrackEvent (..)
  , activeTrackEvents
  , ControlMode (..)
  , ControlModeLockTrack (..)
  , CameraTrackKey (..)
  , ActorTrackKey (..)
  , ActorTrack (..)
  , ScenarioCue (..)
  , ScenarioAsset (..)
  , parseScenarioJson
  , ScenarioCameraPose (..)
  , ScenarioActorPose (..)
  , ScenarioStepOutput (..)
  , ScenarioPlayer
  , startScenarioPlayer
  , isScenarioActive
  , scenarioControlMode
  , skipScenario
  , stepScenarioPlayer
  )
where

import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecodeStrict'
  , withObject
  , withText
  , (.!=)
  , (.:)
  , (.:?)
  )
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..), Vec3 (..))

data CoopPlayerSlot = SlotPlayer1 | SlotPlayer2 | SlotPlayer3
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON CoopPlayerSlot
instance FromJSON CoopPlayerSlot

data CoopInputBundle = CoopInputBundle
  { cibTick :: !Word32
  , cibSlot :: !CoopPlayerSlot
  , cibMove :: !Vec2
  , cibAttack :: !Bool
  , cibSpecialReady :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CoopInputBundle
instance FromJSON CoopInputBundle

data TimelineTrackEvent = TimelineTrackEvent
  { tteStartTick :: !Word32
  , tteEndTick :: !Word32
  , tteTrackName :: !Text
  , tteCueId :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TimelineTrackEvent
instance FromJSON TimelineTrackEvent

activeTrackEvents :: Word32 -> [TimelineTrackEvent] -> [TimelineTrackEvent]
activeTrackEvents tick evs = [e | e <- evs, tick >= e.tteStartTick && tick <= e.tteEndTick]

data ControlMode
  = ControlGameplay
  | ControlScenarioCutscene
  | ControlCoopSynced
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ControlMode where
  toJSON ControlGameplay = toJSON ("gameplay" :: Text)
  toJSON ControlScenarioCutscene = toJSON ("scenario_cutscene" :: Text)
  toJSON ControlCoopSynced = toJSON ("coop_synced" :: Text)

instance FromJSON ControlMode where
  parseJSON = withText "ControlMode" $ \t -> case T.toLower t of
    "gameplay" -> pure ControlGameplay
    "scenario_cutscene" -> pure ControlScenarioCutscene
    "cinematic_locked" -> pure ControlScenarioCutscene
    "coop_synced" -> pure ControlCoopSynced
    other -> fail ("unsupported ControlMode: " <> T.unpack other)

data ControlModeLockTrack = ControlModeLockTrack
  { cmltStartSec :: !Float
  , cmltEndSec :: !Float
  , cmltMode :: !ControlMode
  , cmltBlockPlayerInput :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ControlModeLockTrack

instance FromJSON ControlModeLockTrack where
  parseJSON = withObject "ControlModeLockTrack" $ \o ->
    ControlModeLockTrack
      <$> o .: "start_sec"
      <*> o .: "end_sec"
      <*> o .: "mode"
      <*> o .:? "block_player_input" .!= True

vec3FromList :: [Float] -> Vec3
vec3FromList [x, y, z] = Vec3 x y z
vec3FromList _ = Vec3 0 0 0

data CameraTrackKey = CameraTrackKey
  { ctkTimeSec :: !Float
  , ctkPosition :: !Vec3
  , ctkTarget :: !Vec3
  , ctkFovDeg :: !Float
  , ctkIsCut :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CameraTrackKey

instance FromJSON CameraTrackKey where
  parseJSON = withObject "CameraTrackKey" $ \o -> do
    t <- o .: "time_sec"
    pos <- fromMaybe [0, 0, 0] <$> (o .:? "position" >>= \a -> maybe (o .:? "pos") (pure . Just) a)
    tgt <- o .:? "target" .!= [0, 0, 0]
    fov <- o .:? "fov_deg" .!= 50.0
    isCut <- o .:? "is_cut" .!= False
    pure (CameraTrackKey t (vec3FromList pos) (vec3FromList tgt) fov isCut)

data ActorTrackKey = ActorTrackKey
  { atkTimeSec :: !Float
  , atkPosition :: !Vec3
  , atkYawRad :: !Float
  , atkAnimClip :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActorTrackKey

instance FromJSON ActorTrackKey where
  parseJSON = withObject "ActorTrackKey" $ \o ->
    ActorTrackKey
      <$> o .: "time_sec"
      <*> (vec3FromList <$> o .:? "position" .!= [0, 0, 0])
      <*> o .:? "yaw_rad" .!= 0.0
      <*> o .:? "anim_clip"

data ActorTrack = ActorTrack
  { atActorId :: !Text
  , atKeys :: ![ActorTrackKey]
  , atTimeSec :: !(Maybe Float)
  , atAction :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActorTrack

instance FromJSON ActorTrack where
  parseJSON = withObject "ActorTrack" $ \o ->
    ActorTrack
      <$> o .: "actor_id"
      <*> o .:? "keys" .!= []
      <*> o .:? "time_sec"
      <*> o .:? "action"

data ScenarioCue = ScenarioCue
  { scTimeSec :: !Float
  , scName :: !Text
  , scPayload :: !Value
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ScenarioCue

instance FromJSON ScenarioCue where
  parseJSON = withObject "ScenarioCue" $ \o -> do
    t <- o .: "time_sec"
    nmA <- o .:? "name"
    nmB <- o .:? "kind"
    plA <- o .:? "payload"
    plB <- o .:? "ref"
    pure (ScenarioCue t (fromMaybe "" (nmA <|> nmB)) (fromMaybe Null (plA <|> plB)))

data ScenarioAsset = ScenarioAsset
  { saSchemaVersion :: !Word32
  , saScenarioId :: !Text
  , saFps :: !Float
  , saDurationSec :: !Float
  , saControlModeLocks :: ![ControlModeLockTrack]
  , saCameraTrack :: ![CameraTrackKey]
  , saActorTracks :: ![ActorTrack]
  , saCues :: ![ScenarioCue]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ScenarioAsset

instance FromJSON ScenarioAsset where
  parseJSON = withObject "ScenarioAsset" $ \o ->
    ScenarioAsset
      <$> o .:? "schema_version" .!= 2
      <*> o .: "scenario_id"
      <*> o .:? "fps" .!= 60.0
      <*> o .: "duration_sec"
      <*> o .:? "control_mode_locks" .!= []
      <*> o .:? "camera_track" .!= []
      <*> o .:? "actor_tracks" .!= []
      <*> o .:? "cues" .!= []

parseScenarioJson :: ByteString -> Either Text ScenarioAsset
parseScenarioJson bytes = case eitherDecodeStrict' @ScenarioAsset bytes of
  Left err -> Left (T.pack err)
  Right asset -> Right asset

data ScenarioCameraPose = ScenarioCameraPose
  { scpPosition :: !Vec3
  , scpTarget :: !Vec3
  , scpFovDeg :: !Float
  , scpIsCut :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data ScenarioActorPose = ScenarioActorPose
  { sapActorId :: !Text
  , sapPosition :: !Vec3
  , sapYawRad :: !Float
  , sapAnimClip :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

data ScenarioStepOutput = ScenarioStepOutput
  { ssoTimeSec :: !Float
  , ssoActive :: !Bool
  , ssoControlMode :: !ControlMode
  , ssoPlayerInputBlocked :: !Bool
  , ssoHandedOverToGameplay :: !Bool
  , ssoCamera :: !(Maybe ScenarioCameraPose)
  , ssoActors :: ![ScenarioActorPose]
  , ssoFiredCues :: ![ScenarioCue]
  }
  deriving stock (Eq, Show)

catmullRomF :: Float -> Float -> Float -> Float -> Float -> Float
catmullRomF p0 p1 p2 p3 t =
  let t2 = t * t
      t3 = t2 * t
   in 0.5
        * ( (2.0 * p1)
              + (p2 - p0) * t
              + (2.0 * p0 - 5.0 * p1 + 4.0 * p2 - p3) * t2
              + (3.0 * p1 - p0 - 3.0 * p2 + p3) * t3
          )

catmullRomV3 :: Vec3 -> Vec3 -> Vec3 -> Vec3 -> Float -> Vec3
catmullRomV3 (Vec3 x0 y0 z0) (Vec3 x1 y1 z1) (Vec3 x2 y2 z2) (Vec3 x3 y3 z3) t =
  Vec3 (catmullRomF x0 x1 x2 x3 t) (catmullRomF y0 y1 y2 y3 t) (catmullRomF z0 z1 z2 z3 t)

lerpAngle :: Float -> Float -> Float -> Float
lerpAngle a b t =
  let twoPi = 2.0 * pi
      raw = b - a
      turns = fromIntegral (round (raw / twoPi) :: Int) :: Float
      diff = raw - turns * twoPi
   in a + diff * t

indexAt :: [a] -> Int -> a -> a
indexAt xs i fallback = case drop i xs of
  (x : _) -> x
  [] -> fallback

findSegmentIdx :: (a -> Float) -> [a] -> Float -> Int
findSegmentIdx getT xs t = go 0 xs
 where
  go i (a : b : rest)
    | t >= getT a && t <= getT b = i
    | otherwise = go (i + 1) (b : rest)
  go i _ = max 0 (i - 1)

sampleCameraTrack :: [CameraTrackKey] -> Float -> Maybe ScenarioCameraPose
sampleCameraTrack [] _ = Nothing
sampleCameraTrack [k] _ = Just (ScenarioCameraPose k.ctkPosition k.ctkTarget k.ctkFovDeg k.ctkIsCut)
sampleCameraTrack keys t =
  let n = length keys
      firstK = indexAt keys 0 (error "unreachable")
      lastK = indexAt keys (n - 1) firstK
   in if t <= firstK.ctkTimeSec
        then Just (ScenarioCameraPose firstK.ctkPosition firstK.ctkTarget firstK.ctkFovDeg firstK.ctkIsCut)
        else
          if t >= lastK.ctkTimeSec
            then Just (ScenarioCameraPose lastK.ctkPosition lastK.ctkTarget lastK.ctkFovDeg lastK.ctkIsCut)
            else
              let idx = findSegmentIdx (.ctkTimeSec) keys t
                  k1 = indexAt keys idx firstK
                  k2 = indexAt keys (min (n - 1) (idx + 1)) lastK
               in if k2.ctkIsCut
                    then Just (ScenarioCameraPose k1.ctkPosition k1.ctkTarget k1.ctkFovDeg True)
                    else
                      let k0 = indexAt keys (max 0 (idx - 1)) k1
                          k3 = indexAt keys (min (n - 1) (idx + 2)) k2
                          spanT = max 1.0e-5 (k2.ctkTimeSec - k1.ctkTimeSec)
                          u = max 0.0 (min 1.0 ((t - k1.ctkTimeSec) / spanT))
                       in Just
                            ScenarioCameraPose
                              { scpPosition = catmullRomV3 k0.ctkPosition k1.ctkPosition k2.ctkPosition k3.ctkPosition u
                              , scpTarget = catmullRomV3 k0.ctkTarget k1.ctkTarget k2.ctkTarget k3.ctkTarget u
                              , scpFovDeg = k1.ctkFovDeg + (k2.ctkFovDeg - k1.ctkFovDeg) * u
                              , scpIsCut = False
                              }

sampleActorTrack :: ActorTrack -> Float -> Maybe ScenarioActorPose
sampleActorTrack tr t = case tr.atKeys of
  [] -> case (tr.atTimeSec, tr.atAction) of
    (Just evT, Just act) | t >= evT -> Just (ScenarioActorPose tr.atActorId (Vec3 0 0 0) 0.0 (Just act))
    _ -> Nothing
  [k] -> Just (ScenarioActorPose tr.atActorId k.atkPosition k.atkYawRad k.atkAnimClip)
  keys ->
    let n = length keys
        firstK = indexAt keys 0 (error "unreachable")
        lastK = indexAt keys (n - 1) firstK
     in if t <= firstK.atkTimeSec
          then Just (ScenarioActorPose tr.atActorId firstK.atkPosition firstK.atkYawRad firstK.atkAnimClip)
          else
            if t >= lastK.atkTimeSec
              then Just (ScenarioActorPose tr.atActorId lastK.atkPosition lastK.atkYawRad lastK.atkAnimClip)
              else
                let idx = findSegmentIdx (.atkTimeSec) keys t
                    a = indexAt keys idx firstK
                    b = indexAt keys (min (n - 1) (idx + 1)) lastK
                    spanT = max 1.0e-5 (b.atkTimeSec - a.atkTimeSec)
                    u = max 0.0 (min 1.0 ((t - a.atkTimeSec) / spanT))
                    Vec3 ax ay az = a.atkPosition
                    Vec3 bx by bz = b.atkPosition
                 in Just
                      ScenarioActorPose
                        { sapActorId = tr.atActorId
                        , sapPosition = Vec3 (ax + (bx - ax) * u) (ay + (by - ay) * u) (az + (bz - az) * u)
                        , sapYawRad = lerpAngle a.atkYawRad b.atkYawRad u
                        , sapAnimClip = a.atkAnimClip <|> b.atkAnimClip
                        }

data ScenarioPlayer = ScenarioPlayer
  { spAsset :: !ScenarioAsset
  , spTimeSec :: !Float
  , spActive :: !Bool
  , spControlMode :: !ControlMode
  , spFiredCues :: ![Bool]
  }
  deriving stock (Eq, Show)

startScenarioPlayer :: ScenarioAsset -> ScenarioPlayer
startScenarioPlayer asset0 =
  let sorted =
        asset0
          { saCameraTrack = sortOn (.ctkTimeSec) asset0.saCameraTrack
          , saActorTracks = [tr {atKeys = sortOn (.atkTimeSec) tr.atKeys} | tr <- asset0.saActorTracks]
          , saCues = sortOn (.scTimeSec) asset0.saCues
          }
   in ScenarioPlayer
        { spAsset = sorted
        , spTimeSec = 0.0
        , spActive = True
        , spControlMode = ControlScenarioCutscene
        , spFiredCues = replicate (length sorted.saCues) False
        }

isScenarioActive :: ScenarioPlayer -> Bool
isScenarioActive = (.spActive)

scenarioControlMode :: ScenarioPlayer -> ControlMode
scenarioControlMode = (.spControlMode)

skipScenario :: ScenarioPlayer -> (ScenarioStepOutput, ScenarioPlayer)
skipScenario pl =
  let endT = max 0.0 pl.spAsset.saDurationSec
      pl' =
        pl
          { spActive = False
          , spTimeSec = endT
          , spControlMode = ControlGameplay
          , spFiredCues = replicate (length pl.spFiredCues) True
          }
      out = ScenarioStepOutput endT False ControlGameplay False True Nothing [] []
   in (out, pl')

stepScenarioPlayer :: Float -> ScenarioPlayer -> (ScenarioStepOutput, ScenarioPlayer)
stepScenarioPlayer dtRaw pl
  | not pl.spActive =
      (ScenarioStepOutput pl.spTimeSec False ControlGameplay False False Nothing [] [], pl)
  | otherwise =
      let t = pl.spTimeSec
          zippedCues = zip pl.spAsset.saCues pl.spFiredCues
          (firedRev, flagsRev) =
            foldl'
              ( \(fc, fl) (cue, already) ->
                  if not already && t >= cue.scTimeSec
                    then (cue : fc, True : fl)
                    else (fc, already : fl)
              )
              ([], [])
              zippedCues
          fired = reverse firedRev
          nextFlags = reverse flagsRev
          matchingLock =
            [ lk
            | lk <- pl.spAsset.saControlModeLocks
            , t >= lk.cmltStartSec && t <= lk.cmltEndSec
            ]
          (mode0, blocked0) = case matchingLock of
            (lk : _) -> (lk.cmltMode, lk.cmltBlockPlayerInput)
            [] -> (ControlScenarioCutscene, True)
          cam = sampleCameraTrack pl.spAsset.saCameraTrack t
          actors = [p | tr <- pl.spAsset.saActorTracks, Just p <- [sampleActorTrack tr t]]
          nextT = t + max 0.0 dtRaw
          done = nextT >= max 0.0 pl.spAsset.saDurationSec
          (mode, blocked, handedOver, active) =
            if done then (ControlGameplay, False, True, False) else (mode0, blocked0, False, True)
          pl' =
            pl
              { spTimeSec = nextT
              , spActive = active
              , spControlMode = mode
              , spFiredCues = nextFlags
              }
          out = ScenarioStepOutput t active mode blocked handedOver cam actors fired
       in (out, pl')
