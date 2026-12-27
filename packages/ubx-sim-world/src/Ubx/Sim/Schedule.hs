-- | Fixed 8-phase deterministic `SimSchedule`, `SimPlugin`, `BehaviorRegistry`,
-- generation-cached `TuningParam`, `RelationTable`, isolated `CosmeticWorld`,
-- and race-free `parallelGatherApply` (`ADR-008`, `ADR-009`).
module Ubx.Sim.Schedule
  ( SimPhase (..)
  , SimPlugin (..)
  , SimSchedule (..)
  , emptySchedule
  , addPlugin
  , runScheduleTick
  , BehaviorRegistry (..)
  , emptyBehaviorRegistry
  , registerBehavior
  , lookupBehavior
  , TuningParam (..)
  , mkTuningParam
  , resolveTuningParam
  , RelationTable (..)
  , emptyRelationTable
  , setRelation
  , getRelation
  , CosmeticParticle (..)
  , CosmeticWorld (..)
  , emptyCosmeticWorld
  , emitCosmeticDebris
  , stepCosmeticWorld
  , parallelGatherApply
  )
where

import Control.Parallel.Strategies (parListChunk, rseq, using)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId, unHandle)
import Ubx.Core.Math (Vec3 (..), v3Add, v3Scale)
import Ubx.Sim.World (SimWorld (..), orderedEntities)

data SimPhase
  = PhaseInput
  | PhaseAi
  | PhasePhysics
  | PhaseCombat
  | PhaseNavigation
  | PhaseAnimation
  | PhaseDestruction
  | PhaseTelemetry
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data SimPlugin = SimPlugin
  { spName :: !Text
  , spPhase :: !SimPhase
  , spSystem :: SimWorld -> SimWorld
  }

newtype SimSchedule = SimSchedule
  { ssPlugins :: [SimPlugin]
  }

emptySchedule :: SimSchedule
emptySchedule = SimSchedule []

addPlugin :: SimPlugin -> SimSchedule -> SimSchedule
addPlugin p (SimSchedule ps) = SimSchedule (sortOn (.spPhase) (ps <> [p]))

runScheduleTick :: SimSchedule -> SimWorld -> SimWorld
runScheduleTick (SimSchedule ps) w0 = foldl' (\w p -> p.spSystem w) w0 ps

newtype BehaviorRegistry a = BehaviorRegistry
  { brStrategies :: Map Text a
  }

emptyBehaviorRegistry :: BehaviorRegistry a
emptyBehaviorRegistry = BehaviorRegistry Map.empty

registerBehavior :: Text -> a -> BehaviorRegistry a -> BehaviorRegistry a
registerBehavior key fn (BehaviorRegistry m) = BehaviorRegistry (Map.insert key fn m)

lookupBehavior :: Text -> BehaviorRegistry a -> Maybe a
lookupBehavior key (BehaviorRegistry m) = Map.lookup key m

data TuningParam a = TuningParam
  { tpKey :: !Text
  , tpGeneration :: !Word64
  , tpCachedValue :: !a
  }
  deriving stock (Eq, Show, Generic)

mkTuningParam :: Text -> a -> TuningParam a
mkTuningParam key = TuningParam key 0

resolveTuningParam :: Word64 -> (Text -> Maybe a) -> TuningParam a -> TuningParam a
resolveTuningParam curGen lookupFn tp
  | curGen == tp.tpGeneration = tp
  | otherwise = case lookupFn tp.tpKey of
      Just v -> tp {tpGeneration = curGen, tpCachedValue = v}
      Nothing -> tp {tpGeneration = curGen}

newtype RelationTable = RelationTable
  { rtEdges :: Map (EntityId, EntityId) Float
  }
  deriving stock (Eq, Show)

emptyRelationTable :: RelationTable
emptyRelationTable = RelationTable Map.empty

setRelation :: EntityId -> EntityId -> Float -> RelationTable -> RelationTable
setRelation a b score (RelationTable m) = RelationTable (Map.insert (a, b) score m)

getRelation :: EntityId -> EntityId -> RelationTable -> Float
getRelation a b (RelationTable m) = Map.findWithDefault 0.0 (a, b) m

data CosmeticParticle = CosmeticParticle
  { cpPos :: !Vec3
  , cpVel :: !Vec3
  , cpKind :: !Text
  , cpTtlTicks :: !Int
  }
  deriving stock (Eq, Show, Generic)

-- | Strictly isolated non-authoritative visual debris/smoke world (`ADR-011`).
-- Never included in `SimWorld`'s `BLAKE3` state hash!
newtype CosmeticWorld = CosmeticWorld
  { cwParticles :: [CosmeticParticle]
  }
  deriving stock (Eq, Show, Generic)

emptyCosmeticWorld :: CosmeticWorld
emptyCosmeticWorld = CosmeticWorld []

emitCosmeticDebris :: Text -> Vec3 -> Int -> CosmeticWorld -> CosmeticWorld
emitCosmeticDebris kind origin count (CosmeticWorld ps) =
  let spawned =
        [ CosmeticParticle
            (v3Add origin (Vec3 (fromIntegral i * 0.2 - 0.4) 0.5 0))
            ( Vec3
                (fromIntegral (i `mod` 3) - 1.0)
                (2.5 + fromIntegral i * 0.3)
                (fromIntegral ((i + 1) `mod` 3) - 1.0)
            )
            kind
            45
        | i <- [0 .. max 0 (count - 1)]
        ]
   in CosmeticWorld (take 512 (spawned <> ps))

stepCosmeticWorld :: Float -> CosmeticWorld -> CosmeticWorld
stepCosmeticWorld dt (CosmeticWorld ps) =
  let adv p =
        p
          { cpPos = v3Add p.cpPos (v3Scale dt p.cpVel)
          , cpVel = v3Add p.cpVel (Vec3 0 (-(9.81 * dt)) 0)
          , cpTtlTicks = p.cpTtlTicks - 1
          }
   in CosmeticWorld [adv p | p <- ps, p.cpTtlTicks > 1]

-- | Deterministic 3-step parallel gather -> canonical sort by EntityId -> sequential fold.
-- Guarantees bit-identical `BLAKE3` state hashes between parallel and sequential execution.
parallelGatherApply ::
  Bool ->
  (SimWorld -> EntityId -> d) ->
  (SimWorld -> EntityId -> d -> SimWorld) ->
  SimWorld ->
  SimWorld
parallelGatherApply useParallel gatherFn applyFn w0 =
  let ids = map fst (orderedEntities w0)
      rawDeltas =
        if useParallel
          then [(eid, gatherFn w0 eid) | eid <- ids] `using` parListChunk 16 rseq
          else [(eid, gatherFn w0 eid) | eid <- ids]
      sortedDeltas = sortOn (unHandle . fst) rawDeltas
   in foldl' (\w (eid, d) -> applyFn w eid d) w0 sortedDeltas
