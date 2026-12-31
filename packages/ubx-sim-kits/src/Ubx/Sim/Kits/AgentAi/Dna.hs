-- | Innate physiology, temperament axes, and synaptic plasticity (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.Dna
  ( AgentDna (..)
  , defaultAgentDna
  , AgentDnaPatch (..)
  , mergeAgentDna
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)

data AgentDna = AgentDna
  { adMetabolismHungerRate :: !Float
  , adMetabolismFatigueRate :: !Float
  , adColdSensitivity :: !Float
  , adPainTolerance :: !Float
  , adNaturalHealing :: !Float
  , adNurturing :: !Float
  , adCuriosity :: !Float
  , adCaution :: !Float
  , adAttachment :: !Float
  , adAutonomy :: !Float
  , adResilience :: !Float
  , adPlasticity :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AgentDna
instance FromJSON AgentDna
instance HasJsonSchema AgentDna

defaultAgentDna :: AgentDna
defaultAgentDna =
  AgentDna 1.0 1.0 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.4

data AgentDnaPatch = AgentDnaPatch
  { adpBaseProfile :: !(Maybe Text)
  , adpNurturing :: !(Maybe Float)
  , adpCuriosity :: !(Maybe Float)
  , adpCaution :: !(Maybe Float)
  , adpAttachment :: !(Maybe Float)
  , adpAutonomy :: !(Maybe Float)
  , adpResilience :: !(Maybe Float)
  , adpPlasticity :: !(Maybe Float)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AgentDnaPatch
instance FromJSON AgentDnaPatch
instance HasJsonSchema AgentDnaPatch

clamp01 :: Float -> Float
clamp01 = max 0.0 . min 1.0

mergeAgentDna :: AgentDna -> AgentDnaPatch -> AgentDna
mergeAgentDna base patch =
  base
    { adNurturing = clamp01 (fromMaybe base.adNurturing patch.adpNurturing)
    , adCuriosity = clamp01 (fromMaybe base.adCuriosity patch.adpCuriosity)
    , adCaution = clamp01 (fromMaybe base.adCaution patch.adpCaution)
    , adAttachment = clamp01 (fromMaybe base.adAttachment patch.adpAttachment)
    , adAutonomy = clamp01 (fromMaybe base.adAutonomy patch.adpAutonomy)
    , adResilience = clamp01 (fromMaybe base.adResilience patch.adpResilience)
    , adPlasticity = clamp01 (fromMaybe base.adPlasticity patch.adpPlasticity)
    }
