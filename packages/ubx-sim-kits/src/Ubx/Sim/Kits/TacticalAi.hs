-- | Data-driven `TacticalFsm` + `AiProfile` response curves + `PlayPatternTracker` hook (`Phase 9-A`).
module Ubx.Sim.Kits.TacticalAi
  ( TacticalState (..)
  , ResponseCurvePoint (..)
  , AiResponseCurve (..)
  , evaluateResponseCurve
  , AiProfile (..)
  , defaultSkirmisherProfile
  , TacticalObservation (..)
  , TacticalFsm (..)
  , defaultTacticalFsm
  , decideTacticalFsm
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (SeededRng, nextFloat01)
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.AgentAi.Utility (PlayPatternTracker, dominantPlayHabit)

data TacticalState
  = TacIdle
  | TacPatrol
  | TacApproach
  | TacStrafe
  | TacCommit
  | TacRetreat
  | TacRecover
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON TacticalState
instance FromJSON TacticalState
instance HasJsonSchema TacticalState

data ResponseCurvePoint = ResponseCurvePoint
  { rcpX :: !Float
  , rcpY :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ResponseCurvePoint
instance FromJSON ResponseCurvePoint
instance HasJsonSchema ResponseCurvePoint

data AiResponseCurve = AiResponseCurve
  { arcName :: !Text
  , arcPoints :: ![ResponseCurvePoint]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AiResponseCurve
instance FromJSON AiResponseCurve
instance HasJsonSchema AiResponseCurve

evaluateResponseCurve :: AiResponseCurve -> Float -> Float
evaluateResponseCurve (AiResponseCurve _ pts) x =
  case pts of
    [] -> 0.0
    [p] -> p.rcpY
    (p0 : rest)
      | x <= p0.rcpX -> p0.rcpY
      | otherwise -> go p0 rest
 where
  go prev [] = prev.rcpY
  go prev (cur : more)
    | x <= cur.rcpX =
        let t = max 0.0 (min 1.0 ((x - prev.rcpX) / max 1e-6 (cur.rcpX - prev.rcpX)))
         in prev.rcpY + (cur.rcpY - prev.rcpY) * t
    | otherwise = go cur more

data AiProfile = AiProfile
  { apId :: !Text
  , apPreferredRangeM :: !Float
  , apRetreatHpRatio :: !Float
  , apAggression :: !Float
  , apStrafeBias :: !Float
  , apAttackCurve :: !AiResponseCurve
  , apRetreatCurve :: !AiResponseCurve
  , apCounterHabitThreshold :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AiProfile
instance FromJSON AiProfile
instance HasJsonSchema AiProfile

defaultSkirmisherProfile :: AiProfile
defaultSkirmisherProfile =
  AiProfile
    { apId = "skirmisher"
    , apPreferredRangeM = 3.2
    , apRetreatHpRatio = 0.25
    , apAggression = 0.65
    , apStrafeBias = 0.4
    , apAttackCurve =
        AiResponseCurve
          "attack_by_range"
          [ ResponseCurvePoint 0.0 0.95
          , ResponseCurvePoint 3.5 0.72
          , ResponseCurvePoint 8.0 0.12
          ]
    , apRetreatCurve =
        AiResponseCurve
          "retreat_by_hp"
          [ ResponseCurvePoint 0.0 0.98
          , ResponseCurvePoint 0.25 0.65
          , ResponseCurvePoint 0.7 0.05
          ]
    , apCounterHabitThreshold = 0.55
    }

data TacticalObservation = TacticalObservation
  { toDistanceM :: !Float
  , toSelfHpRatio :: !Float
  , toSelfStaminaRatio :: !Float
  , toTargetAttacking :: !Bool
  , toAllyCountNearby :: !Word32
  }
  deriving stock (Eq, Show)

data TacticalFsm = TacticalFsm
  { tfState :: !TacticalState
  , tfTicksInState :: !Word32
  , tfTransitions :: !Word32
  }
  deriving stock (Eq, Show)

defaultTacticalFsm :: TacticalFsm
defaultTacticalFsm = TacticalFsm TacIdle 0 0

decideTacticalFsm ::
  AiProfile ->
  TacticalObservation ->
  Maybe PlayPatternTracker ->
  SeededRng ->
  TacticalFsm ->
  (TacticalState, Text, TacticalFsm, SeededRng)
decideTacticalFsm profile obs mTracker rng0 fsm =
  let retreatScore = evaluateResponseCurve profile.apRetreatCurve obs.toSelfHpRatio
      attackScore = evaluateResponseCurve profile.apAttackCurve obs.toDistanceM * profile.apAggression
      habitCounter = case mTracker >>= dominantPlayHabit of
        Just (_, ratio) -> ratio >= profile.apCounterHabitThreshold
        Nothing -> False
      (next, intent, rngF)
        | obs.toSelfStaminaRatio < 0.15 = (TacRecover, "recover_stamina", rng0)
        | obs.toSelfHpRatio <= profile.apRetreatHpRatio && retreatScore > 0.5 =
            (TacRetreat, "disengage_low_hp", rng0)
        | obs.toTargetAttacking && habitCounter = (TacStrafe, "counter_habit_evade", rng0)
        | obs.toDistanceM > profile.apPreferredRangeM + 1.5 = (TacApproach, "close_distance", rng0)
        | otherwise =
            let (r1, rng1) = nextFloat01 rng0
             in if attackScore > 0.35 + r1 * 0.2
                  then (TacCommit, "commit_action", rng1)
                  else
                    let (r2, rng2) = nextFloat01 rng1
                     in if r2 < profile.apStrafeBias
                          then (TacStrafe, "strafe_pressure", rng2)
                          else (TacIdle, "observe", rng2)
      fsm' =
        if next /= fsm.tfState
          then TacticalFsm next 0 (fsm.tfTransitions + 1)
          else fsm {tfTicksInState = fsm.tfTicksInState + 1}
   in (next, intent, fsm', rngF)
