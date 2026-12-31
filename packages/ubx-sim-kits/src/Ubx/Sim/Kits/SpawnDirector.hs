-- | Deterministic `SeededRng` weighted wave/encounter spawn director (`Phase 9-A`).
module Ubx.Sim.Kits.SpawnDirector
  ( SpawnPoolEntry (..)
  , SpawnDirectorConfig (..)
  , defaultSkirmishSpawnPool
  , WeightedSpawnDirector (..)
  , mkWeightedSpawnDirector
  , spawnWeightedWave
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (SeededRng, nextFloat01)
import Ubx.Core.Schema (HasJsonSchema)

data SpawnPoolEntry = SpawnPoolEntry
  { speArchetypeId :: !Text
  , speWeight :: !Float
  , speBudgetCost :: !Float
  , speMinThreat :: !Float
  , speMaxConcurrent :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SpawnPoolEntry
instance FromJSON SpawnPoolEntry
instance HasJsonSchema SpawnPoolEntry

data SpawnDirectorConfig = SpawnDirectorConfig
  { sdcWaveBudget :: !Float
  , sdcMaxTotalActive :: !Word32
  , sdcPool :: ![SpawnPoolEntry]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SpawnDirectorConfig
instance FromJSON SpawnDirectorConfig
instance HasJsonSchema SpawnDirectorConfig

defaultSkirmishSpawnPool :: SpawnDirectorConfig
defaultSkirmishSpawnPool =
  SpawnDirectorConfig
    { sdcWaveBudget = 12.0
    , sdcMaxTotalActive = 10
    , sdcPool =
        [ SpawnPoolEntry "trooper" 4.0 1.5 0.0 6
        , SpawnPoolEntry "skirmisher" 2.5 2.5 0.25 4
        , SpawnPoolEntry "champion" 1.0 5.0 0.65 1
        ]
    }

newtype WeightedSpawnDirector = WeightedSpawnDirector
  { wsdConfig :: SpawnDirectorConfig
  }
  deriving stock (Eq, Show)

mkWeightedSpawnDirector :: SpawnDirectorConfig -> WeightedSpawnDirector
mkWeightedSpawnDirector = WeightedSpawnDirector

pickWeighted :: [SpawnPoolEntry] -> Float -> Maybe SpawnPoolEntry
pickWeighted [] _ = Nothing
pickWeighted [x] _ = Just x
pickWeighted (x : xs) roll
  | roll <= x.speWeight = Just x
  | otherwise = pickWeighted xs (roll - x.speWeight)

spawnWeightedWave ::
  WeightedSpawnDirector ->
  Float ->
  Map Text Word32 ->
  SeededRng ->
  ([Text], SeededRng)
spawnWeightedWave (WeightedSpawnDirector cfg) threatLevel active0 rng0 =
  go cfg.sdcWaveBudget (sum (Map.elems active0)) active0 rng0 []
 where
  go remBudget totalAct counts rng acc
    | totalAct >= cfg.sdcMaxTotalActive || remBudget <= 0.0 = (reverse acc, rng)
    | otherwise =
        let cands =
              [ e
              | e <- cfg.sdcPool
              , e.speWeight > 0.0
              , e.speBudgetCost <= remBudget
              , e.speMinThreat <= threatLevel
              , Map.findWithDefault 0 e.speArchetypeId counts < e.speMaxConcurrent
              ]
            totalW = foldl' (\s e -> s + e.speWeight) 0.0 cands
            (u, rng1) = nextFloat01 rng
         in case pickWeighted cands (u * totalW) of
              Nothing -> (reverse acc, rng)
              Just ch ->
                go
                  (remBudget - ch.speBudgetCost)
                  (totalAct + 1)
                  (Map.insertWith (+) ch.speArchetypeId 1 counts)
                  rng1
                  (ch.speArchetypeId : acc)
