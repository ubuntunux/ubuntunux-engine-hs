-- | Self-monitoring efference-copy feedback loop (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.SelfMonitor
  ( InteroceptiveSnapshot (..)
  , ActionEpisodeTrace (..)
  , SelfMonitor (..)
  , emptySelfMonitor
  , beginEpisode
  , finishEpisode
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.AgentAi.Synapse (AffectDrive, NeuralMemoryGraph, reinforceAction)

data InteroceptiveSnapshot = InteroceptiveSnapshot
  { isHpRatio :: !Float
  , isFatigue :: !Float
  , isDistress :: !Float
  , isWarmth :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON InteroceptiveSnapshot
instance FromJSON InteroceptiveSnapshot
instance HasJsonSchema InteroceptiveSnapshot

data ActionEpisodeTrace = ActionEpisodeTrace
  { aetAction :: !Text
  , aetDrive :: !AffectDrive
  , aetBefore :: !InteroceptiveSnapshot
  , aetExpectedRelief :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActionEpisodeTrace
instance FromJSON ActionEpisodeTrace
instance HasJsonSchema ActionEpisodeTrace

data SelfMonitor = SelfMonitor
  { smActiveTrace :: !(Maybe ActionEpisodeTrace)
  , smEpisodesEvaluated :: !Word64
  , smCumulativePredictionError :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SelfMonitor
instance FromJSON SelfMonitor
instance HasJsonSchema SelfMonitor

emptySelfMonitor :: SelfMonitor
emptySelfMonitor = SelfMonitor Nothing 0 0.0

beginEpisode :: Text -> AffectDrive -> InteroceptiveSnapshot -> Float -> SelfMonitor -> SelfMonitor
beginEpisode action drive before expRelief sm =
  sm
    { smActiveTrace =
        Just (ActionEpisodeTrace action drive before (max 0.0 (min 1.0 expRelief)))
    }

finishEpisode ::
  InteroceptiveSnapshot ->
  Float ->
  SelfMonitor ->
  NeuralMemoryGraph ->
  (Maybe Float, SelfMonitor, NeuralMemoryGraph)
finishEpisode after plasticity sm g =
  case sm.smActiveTrace of
    Nothing -> (Nothing, sm, g)
    Just tr ->
      let actualRelief =
            (tr.aetBefore.isDistress - after.isDistress)
              + (after.isHpRatio - tr.aetBefore.isHpRatio) * 0.5
              + (tr.aetBefore.isFatigue - after.isFatigue) * 0.4
          predErr = actualRelief - tr.aetExpectedRelief
          delta = max (-0.3) (min 0.3 (predErr * max 0.05 (min 1.0 plasticity) * 0.35))
          sm' =
            sm
              { smActiveTrace = Nothing
              , smEpisodesEvaluated = sm.smEpisodesEvaluated + 1
              , smCumulativePredictionError = sm.smCumulativePredictionError + predErr
              }
          g' = reinforceAction tr.aetDrive tr.aetAction delta False g
       in (Just predErr, sm', g')
