-- | 6-module AI foundation: DNA, Synapse LTP, SelfMonitor, Volition, Utility, Mind/Somatic (`ADR-008`).
module Ubx.Sim.Kits.AgentAi
  ( NpcDna (..)
  , SynapseLtp (..)
  , reinforceSynapse
  , SelfMonitorState (..)
  , VolitionGoal (..)
  , UtilityAction (..)
  , chooseUtilityAction
  , SomaticState (..)
  , MindStorylet (..)
  , module Ubx.Sim.Kits.AgentAi.Dna
  , module Ubx.Sim.Kits.AgentAi.Synapse
  , module Ubx.Sim.Kits.AgentAi.SelfMonitor
  , module Ubx.Sim.Kits.AgentAi.Volition
  , module Ubx.Sim.Kits.AgentAi.Utility
  , module Ubx.Sim.Kits.AgentAi.Mind
  , runParallelNpcSim
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Math (Transform (..), Vec3 (..), v3Add)
import Ubx.Sim.Kits.AgentAi.Dna
import Ubx.Sim.Kits.AgentAi.Mind
import Ubx.Sim.Kits.AgentAi.SelfMonitor
import Ubx.Sim.Kits.AgentAi.Synapse
import Ubx.Sim.Kits.AgentAi.Utility
import Ubx.Sim.Kits.AgentAi.Volition
import Ubx.Sim.Schedule (parallelGatherApply)
import Ubx.Sim.World (SimWorld (..), getTransform, setTransform)

data NpcDna = NpcDna
  { ndAggression :: !Float
  , ndCourage :: !Float
  , ndTeamwork :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NpcDna
instance FromJSON NpcDna

data SynapseLtp = SynapseLtp
  { slWeight :: !Float
  , slSuccessCount :: !Int
  }
  deriving stock (Eq, Show, Generic)

reinforceSynapse :: Float -> SynapseLtp -> SynapseLtp
reinforceSynapse reward (SynapseLtp w cnt) =
  SynapseLtp (max 0.0 (min 2.0 (w + reward * 0.1))) (if reward > 0 then cnt + 1 else cnt)

data SelfMonitorState = SelfMonitorState
  { smHpRatio :: !Float
  , smEnergyRatio :: !Float
  , smThreatPct :: !Float
  }
  deriving stock (Eq, Show, Generic)

data VolitionGoal = GoalDefend | GoalAssault | GoalRetreat | GoalSynergy
  deriving stock (Eq, Ord, Show, Generic)

data UtilityAction = UtilityAction
  { uaGoal :: !VolitionGoal
  , uaScore :: !Float
  }
  deriving stock (Eq, Show, Generic)

chooseUtilityAction :: NpcDna -> SelfMonitorState -> UtilityAction
chooseUtilityAction dna mon =
  let cands =
        [ UtilityAction GoalSynergy (if mon.smEnergyRatio > 0.8 then 1.5 + dna.ndTeamwork else 0.1)
        , UtilityAction GoalAssault (dna.ndAggression * mon.smHpRatio)
        , UtilityAction GoalDefend ((1.0 - mon.smHpRatio) * 0.8 + mon.smThreatPct * 0.01)
        , UtilityAction GoalRetreat ((1.0 - dna.ndCourage) * (1.0 - mon.smHpRatio))
        ]
   in case sortOn (Down . (.uaScore)) cands of
        (best : _) -> best
        [] -> UtilityAction GoalDefend 0.0

data SomaticState = SomaticState
  { ssAdrenaline :: !Float
  , ssFatigue :: !Float
  }
  deriving stock (Eq, Show, Generic)

data MindStorylet = MindStorylet
  { msId :: !Text
  , msTriggerTag :: !Text
  , msWeight :: !Float
  }
  deriving stock (Eq, Show, Generic)

-- | Runs `ticks` deterministic parallel-vs-sequential NPC simulation steps on `SimWorld`.
runParallelNpcSim :: Bool -> Word64 -> SimWorld -> SimWorld
runParallelNpcSim usePar ticks w0 =
  let gather w eid =
        case getTransform eid w of
          Nothing -> Vec3 0 0 0
          Just tr ->
            let s = sin (tr.trPosition.v3x * 0.1 + fromIntegral (w.swTick `mod` 60) * 0.05)
             in Vec3 (0.01 * s) 0 (0.005 * cos (tr.trPosition.v3z * 0.1))
      apply w eid delta =
        case getTransform eid w of
          Nothing -> w
          Just tr -> setTransform eid (tr {trPosition = v3Add tr.trPosition delta}) w
      stepOne = parallelGatherApply usePar gather apply
   in iterate stepOne w0 !! fromIntegral ticks
