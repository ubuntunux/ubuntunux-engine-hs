-- | 8-channel `AffectDrive` vector & deterministic `NeuralMemoryGraph` with habituation & LTP (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.Synapse
  ( AffectDrive (..)
  , allAffectDrives
  , AffectVector (..)
  , emptyAffectVector
  , getAffect
  , setAffect
  , decayAffects
  , SynapseEdge (..)
  , ActionSynapseEdge (..)
  , NeuralMemoryGraph (..)
  , emptyNeuralMemoryGraph
  , reinforceStimulus
  , reinforceAction
  , evaluateStimulus
  , actionNeuralMultiplier
  , sleepPrune
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector qualified as V
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)

data AffectDrive
  = DriveSurvival
  | DriveSafety
  | DriveWarmth
  | DriveBond
  | DriveCaregiving
  | DriveMastery
  | DriveRest
  | DriveDistress
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON AffectDrive
instance FromJSON AffectDrive
instance HasJsonSchema AffectDrive

allAffectDrives :: [AffectDrive]
allAffectDrives = [minBound .. maxBound]

newtype AffectVector = AffectVector
  { avValues :: V.Vector Float
  }
  deriving stock (Eq, Show, Generic)

emptyAffectVector :: AffectVector
emptyAffectVector = AffectVector (V.replicate 8 0.0)

getAffect :: AffectDrive -> AffectVector -> Float
getAffect d (AffectVector vs) = fromMaybe 0.0 (vs V.!? fromEnum d)

setAffect :: AffectDrive -> Float -> AffectVector -> AffectVector
setAffect d val (AffectVector vs) =
  let c = max 0.0 (min 1.0 val)
   in AffectVector (vs V.// [(fromEnum d, c)])

decayAffects :: Float -> AffectVector -> AffectVector
decayAffects rate (AffectVector vs) =
  let keep = max 0.0 (1.0 - max 0.0 (min 1.0 rate))
   in AffectVector (V.map (* keep) vs)

data SynapseEdge = SynapseEdge
  { seWeight :: !Float
  , seHabituation :: !Float
  , seIsPermanent :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SynapseEdge
instance FromJSON SynapseEdge
instance HasJsonSchema SynapseEdge

data ActionSynapseEdge = ActionSynapseEdge
  { aseWeight :: !Float
  , aseIsPermanent :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActionSynapseEdge
instance FromJSON ActionSynapseEdge
instance HasJsonSchema ActionSynapseEdge

data NeuralMemoryGraph = NeuralMemoryGraph
  { nmgStimEdges :: !(Map (Text, AffectDrive) SynapseEdge)
  , nmgActionEdges :: !(Map (AffectDrive, Text) ActionSynapseEdge)
  }
  deriving stock (Eq, Show, Generic)

emptyNeuralMemoryGraph :: NeuralMemoryGraph
emptyNeuralMemoryGraph = NeuralMemoryGraph Map.empty Map.empty

clampSigned :: Float -> Float
clampSigned = max (-1.0) . min 1.0

reinforceStimulus :: Text -> AffectDrive -> Float -> Bool -> NeuralMemoryGraph -> NeuralMemoryGraph
reinforceStimulus stim drive delta permLtp g =
  let key = (stim, drive)
      cur = Map.findWithDefault (SynapseEdge 0.0 0.0 False) key g.nmgStimEdges
      atten = 1.0 - max 0.0 (min 0.85 cur.seHabituation)
      next =
        SynapseEdge
          (clampSigned (cur.seWeight + delta * atten))
          (min 0.85 (cur.seHabituation + 0.04))
          (cur.seIsPermanent || permLtp)
   in g {nmgStimEdges = Map.insert key next g.nmgStimEdges}

reinforceAction :: AffectDrive -> Text -> Float -> Bool -> NeuralMemoryGraph -> NeuralMemoryGraph
reinforceAction drive action delta permLtp g =
  let key = (drive, action)
      cur = Map.findWithDefault (ActionSynapseEdge 0.0 False) key g.nmgActionEdges
      next = ActionSynapseEdge (clampSigned (cur.aseWeight + delta)) (cur.aseIsPermanent || permLtp)
   in g {nmgActionEdges = Map.insert key next g.nmgActionEdges}

evaluateStimulus :: Text -> NeuralMemoryGraph -> AffectVector -> AffectVector
evaluateStimulus stim g vec0 =
  foldl' step vec0 allAffectDrives
 where
  step v d = case Map.lookup (stim, d) g.nmgStimEdges of
    Nothing -> v
    Just e ->
      let eff = e.seWeight * (1.0 - e.seHabituation * 0.5)
       in setAffect d (getAffect d v + eff) v

actionNeuralMultiplier :: AffectVector -> Text -> NeuralMemoryGraph -> Float
actionNeuralMultiplier affects action g =
  let bias =
        foldl'
          ( \acc d -> case Map.lookup (d, action) g.nmgActionEdges of
              Nothing -> acc
              Just e -> acc + getAffect d affects * e.aseWeight
          )
          0.0
          allAffectDrives
   in max 0.2 (min 2.5 (1.0 + bias))

sleepPrune :: Float -> NeuralMemoryGraph -> (Int, NeuralMemoryGraph)
sleepPrune minAbsW g =
  let before = Map.size g.nmgStimEdges + Map.size g.nmgActionEdges
      stim' =
        Map.mapMaybe
          ( \e ->
              if e.seIsPermanent || abs e.seWeight >= minAbsW
                then Just (e {seHabituation = max 0.0 (e.seHabituation * 0.35)})
                else Nothing
          )
          g.nmgStimEdges
      act' =
        Map.filter (\e -> e.aseIsPermanent || abs e.aseWeight >= minAbsW) g.nmgActionEdges
      after = Map.size stim' + Map.size act'
   in (max 0 (before - after), NeuralMemoryGraph stim' act')
