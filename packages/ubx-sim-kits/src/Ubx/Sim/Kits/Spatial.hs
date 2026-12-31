-- | Pure CPU spatial authority: HeightField hole mask query, flat `CollisionBvh`,
-- `ChunkCoord`, and `WorldCellStreamer` floor-safety lock (`ADR-008`, `ADR-010`).
module Ubx.Sim.Kits.Spatial
  ( BvhEntry (..)
  , CollisionBvh (..)
  , buildCollisionBvh
  , bvhQueryAabb
  , bvhRaycast
  , ChunkCoord (..)
  , chunkCoordOf
  , WorldCellStreamer (..)
  , updateCellStreamer
  , mkHeightFieldFromFn
  , mkFlatHeightField
  , sampleGroundHeightSafe
  , sampleHeightFieldNormal
  )
where

import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId, unHandle)
import Ubx.Core.Math
import Ubx.Core.Schema (HeightField (..), sampleHeightBilinear)

data BvhEntry = BvhEntry
  { beEntity :: !EntityId
  , beBounds :: !Aabb
  , beCameraOnly :: !Bool
  }
  deriving stock (Eq, Show, Generic)

newtype CollisionBvh = CollisionBvh
  { cbEntries :: [BvhEntry]
  }
  deriving stock (Eq, Show, Generic)

buildCollisionBvh :: [BvhEntry] -> CollisionBvh
buildCollisionBvh = CollisionBvh . sortOn (unHandle . (.beEntity))

aabbOverlaps :: Aabb -> Aabb -> Bool
aabbOverlaps a b =
  a.aabbMin.v3x <= b.aabbMax.v3x
    && a.aabbMax.v3x >= b.aabbMin.v3x
    && a.aabbMin.v3y <= b.aabbMax.v3y
    && a.aabbMax.v3y >= b.aabbMin.v3y
    && a.aabbMin.v3z <= b.aabbMax.v3z
    && a.aabbMax.v3z >= b.aabbMin.v3z

bvhQueryAabb :: Bool -> Aabb -> CollisionBvh -> [EntityId]
bvhQueryAabb includeCameraOnly box (CollisionBvh es) =
  [e.beEntity | e <- es, includeCameraOnly || not e.beCameraOnly, aabbOverlaps box e.beBounds]

-- | Slab ray-AABB intersection returning closest hit `(EntityId, tHit)`.
bvhRaycast :: Vec3 -> Vec3 -> Float -> CollisionBvh -> Maybe (EntityId, Float)
bvhRaycast origin dir maxDist (CollisionBvh es) =
  let nd = safeNormalize dir
      hitOne e =
        let slab o d lo hi
              | abs d < 1e-6 = if o >= lo && o <= hi then Just (0, maxDist) else Nothing
              | otherwise =
                  let t1 = (lo - o) / d
                      t2 = (hi - o) / d
                   in Just (min t1 t2, max t1 t2)
         in do
              (tx0, tx1) <- slab origin.v3x nd.v3x e.beBounds.aabbMin.v3x e.beBounds.aabbMax.v3x
              (ty0, ty1) <- slab origin.v3y nd.v3y e.beBounds.aabbMin.v3y e.beBounds.aabbMax.v3y
              (tz0, tz1) <- slab origin.v3z nd.v3z e.beBounds.aabbMin.v3z e.beBounds.aabbMax.v3z
              let tMin = maximum [tx0, ty0, tz0, 0]
                  tMax = minimum [tx1, ty1, tz1, maxDist]
              if tMin <= tMax then Just (e.beEntity, tMin) else Nothing
      hits = mapMaybe hitOne es
   in case sortOn snd hits of
        (best : _) -> Just best
        [] -> Nothing

data ChunkCoord = ChunkCoord
  { ccX :: !Int
  , ccZ :: !Int
  }
  deriving stock (Eq, Ord, Show, Generic)

chunkCoordOf :: Float -> Vec3 -> ChunkCoord
chunkCoordOf cellSize p =
  let cs = max 1.0 cellSize
   in ChunkCoord (floor (p.v3x / cs)) (floor (p.v3z / cs))

data WorldCellStreamer = WorldCellStreamer
  { wcsCellSize :: !Float
  , wcsLoaded :: !(Set ChunkCoord)
  , wcsFloorSafetyLocked :: !Bool
  , wcsEpoch :: !Word64
  }
  deriving stock (Eq, Show, Generic)

updateCellStreamer :: Vec3 -> WorldCellStreamer -> WorldCellStreamer
updateCellStreamer playerPos st =
  let cur = chunkCoordOf st.wcsCellSize playerPos
      ready = Set.member cur st.wcsLoaded
      neighbors =
        Set.fromList
          [ChunkCoord (cur.ccX + dx) (cur.ccZ + dz) | dx <- [-1 .. 1], dz <- [-1 .. 1]]
   in st
        { wcsLoaded = Set.union st.wcsLoaded neighbors
        , wcsFloorSafetyLocked = not ready
        , wcsEpoch = st.wcsEpoch + 1
        }

mkHeightFieldFromFn ::
  Int ->
  Int ->
  Float ->
  (Float -> Float -> Float) ->
  (Float -> Float -> Bool) ->
  HeightField
mkHeightFieldFromFn wRaw hRaw cellRaw heightFn holeFn =
  let w = max 2 wRaw
      h = max 2 hRaw
      cs = max 0.05 cellRaw
      ox = -(fromIntegral (w - 1) * cs * 0.5)
      oz = -(fromIntegral (h - 1) * cs * 0.5)
      wx idx = ox + fromIntegral (idx `mod` w) * cs
      wz idx = oz + fromIntegral (idx `div` w) * cs
      heights = VU.generate (w * h) (\i -> heightFn (wx i) (wz i))
      holes = VU.generate (w * h) (\i -> holeFn (wx i) (wz i))
   in HeightField w h cs ox oz heights holes

mkFlatHeightField :: Int -> Int -> Float -> Float -> HeightField
mkFlatHeightField w h cs y = mkHeightFieldFromFn w h cs (\_ _ -> y) (\_ _ -> False)

sampleGroundHeightSafe :: HeightField -> Float -> Float -> Float
sampleGroundHeightSafe hf x z =
  fromMaybe 0.0 (sampleHeightBilinear hf x z)

sampleHeightFieldNormal :: HeightField -> Float -> Float -> Vec3
sampleHeightFieldNormal hf x z =
  let eps = max 0.05 (hf.hfCellSizeM * 0.5)
      hx0 = sampleGroundHeightSafe hf (x - eps) z
      hx1 = sampleGroundHeightSafe hf (x + eps) z
      hz0 = sampleGroundHeightSafe hf x (z - eps)
      hz1 = sampleGroundHeightSafe hf x (z + eps)
      n = safeNormalize (Vec3 (hx0 - hx1) (2.0 * eps) (hz0 - hz1))
   in if v3LengthSq n <= 1e-12 then Vec3 0 1 0 else n
