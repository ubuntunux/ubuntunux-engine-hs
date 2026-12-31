-- | 8-bin 3-axis Surface-Area-Heuristic (SAH) layered AABB BVH & CompoundCollider (`Phase 8-C`).
-- Pure CPU, zero IO, deterministic left/right ordering.
module Ubx.Sim.Kits.SpatialBvh
  ( layerDefault
  , layerCameraCollision
  , layerHitbox
  , layerRagdoll
  , layerAll
  , CollisionVolume (..)
  , RayHit (..)
  , CompoundShape (..)
  , CompoundCollider (..)
  , compoundWorldAabb
  , SahBvh
  , emptySahBvh
  , insertSahVolume
  , buildSahBvh
  , rebuildSahBvh
  , sahVolumeCount
  , sahNodeCount
  , sahVolumes
  , sahRaycast
  , sahRaycastWithStats
  , sahAabbOverlap
  , sahSphereOverlap
  )
where

import Data.Bits ((.&.), (.|.))
import Data.List (nub, sort)
import Data.Maybe (fromMaybe)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word32)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math
  ( Aabb (..)
  , Transform
  , Vec3 (..)
  , Vec4 (..)
  , mat4Mul
  , mat4MulVec4
  , safeNormalize
  , transformToWorldMatrix
  , v3Max
  , v3Min
  )

layerDefault, layerCameraCollision, layerHitbox, layerRagdoll, layerAll :: Word32
layerDefault = 1
layerCameraCollision = 2
layerHitbox = 4
layerRagdoll = 8
layerAll = maxBound

sahBins, maxLeafSize :: Int
sahBins = 8
maxLeafSize = 4

data CollisionVolume = CollisionVolume
  { cvEntity :: !EntityId
  , cvAabb :: !Aabb
  , cvLayerMask :: !Word32
  }
  deriving stock (Eq, Show)

data RayHit = RayHit
  { rhEntity :: !EntityId
  , rhDistance :: !Float
  , rhPoint :: !Vec3
  , rhNormal :: !Vec3
  }
  deriving stock (Eq, Show)

data CompoundShape
  = CShapeBox !Vec3
  | CShapeSphere !Float
  | CShapeCapsuleY !Float !Float
  | CShapeConvexHull ![Vec3]
  deriving stock (Eq, Show)

newtype CompoundCollider = CompoundCollider
  { ccParts :: [(Transform, CompoundShape)]
  }
  deriving stock (Eq, Show)

compoundWorldAabb :: Transform -> CompoundCollider -> Aabb
compoundWorldAabb world (CompoundCollider parts) =
  let wm = transformToWorldMatrix world
      partPts (localTf, shape) =
        let m = mat4Mul wm (transformToWorldMatrix localTf)
            xform (Vec3 x y z) =
              let r = mat4MulVec4 m (Vec4 x y z 1.0)
               in Vec3 r.v4x r.v4y r.v4z
            boxPts (Vec3 hx hy hz) =
              [ xform (Vec3 (sx * hx) (sy * hy) (sz * hz))
              | sx <- [-1.0, 1.0]
              , sy <- [-1.0, 1.0]
              , sz <- [-1.0, 1.0]
              ]
         in case shape of
              CShapeBox he -> boxPts he
              CShapeSphere r -> boxPts (Vec3 r r r)
              CShapeCapsuleY hh r -> boxPts (Vec3 r (hh + r) r)
              CShapeConvexHull ps -> map xform ps
   in case concatMap partPts parts of
        [] -> Aabb (Vec3 (-0.5) (-0.5) (-0.5)) (Vec3 0.5 0.5 0.5)
        (p : ps) -> foldl' (\(Aabb lo hi) v -> Aabb (v3Min lo v) (v3Max hi v)) (Aabb p p) ps

data SahNode
  = SahLeaf !Aabb !Word32 !(Vector CollisionVolume)
  | SahBranch !Aabb !Word32 !SahNode !SahNode
  deriving stock (Eq, Show)

data SahBvh = SahBvh
  { sbVolumes :: !(Vector CollisionVolume)
  , sbRoot :: !(Maybe SahNode)
  }
  deriving stock (Eq, Show)

emptySahBvh :: SahBvh
emptySahBvh = SahBvh V.empty Nothing

insertSahVolume :: EntityId -> Aabb -> Word32 -> SahBvh -> SahBvh
insertSahVolume eid box mask bvh =
  SahBvh (V.snoc bvh.sbVolumes (CollisionVolume eid box mask)) Nothing

buildSahBvh :: [CollisionVolume] -> SahBvh
buildSahBvh vols = rebuildSahBvh (SahBvh (V.fromList vols) Nothing)

sahVolumeCount :: SahBvh -> Int
sahVolumeCount = V.length . (.sbVolumes)

sahVolumes :: SahBvh -> Vector CollisionVolume
sahVolumes = (.sbVolumes)

nodeCount :: SahNode -> Int
nodeCount (SahLeaf {}) = 1
nodeCount (SahBranch _ _ l r) = 1 + nodeCount l + nodeCount r

sahNodeCount :: SahBvh -> Int
sahNodeCount bvh = maybe 0 nodeCount bvh.sbRoot

nodeBounds :: SahNode -> Aabb
nodeBounds (SahLeaf b _ _) = b
nodeBounds (SahBranch b _ _ _) = b

nodeLayers :: SahNode -> Word32
nodeLayers (SahLeaf _ m _) = m
nodeLayers (SahBranch _ m _ _) = m

emptyAabb :: Aabb
emptyAabb =
  let inf = 1.0 / 0.0
   in Aabb (Vec3 inf inf inf) (Vec3 (-inf) (-inf) (-inf))

unionAabb :: Aabb -> Aabb -> Aabb
unionAabb (Aabb lo1 hi1) (Aabb lo2 hi2) = Aabb (v3Min lo1 lo2) (v3Max hi1 hi2)

surfaceArea :: Aabb -> Float
surfaceArea (Aabb (Vec3 x0 y0 z0) (Vec3 x1 y1 z1)) =
  let ex = x1 - x0
      ey = y1 - y0
      ez = z1 - z0
   in if ex < 0.0 || ey < 0.0 || ez < 0.0 then 0.0 else 2.0 * (ex * ey + ey * ez + ez * ex)

boxCenter :: Aabb -> Vec3
boxCenter (Aabb (Vec3 x0 y0 z0) (Vec3 x1 y1 z1)) =
  Vec3 ((x0 + x1) * 0.5) ((y0 + y1) * 0.5) ((z0 + z1) * 0.5)

axisVal :: Int -> Vec3 -> Float
axisVal 0 (Vec3 x _ _) = x
axisVal 1 (Vec3 _ y _) = y
axisVal _ (Vec3 _ _ z) = z

aabbsOverlap :: Aabb -> Aabb -> Bool
aabbsOverlap (Aabb (Vec3 ax0 ay0 az0) (Vec3 ax1 ay1 az1)) (Aabb (Vec3 bx0 by0 bz0) (Vec3 bx1 by1 bz1)) =
  ax0 <= bx1 && ax1 >= bx0 && ay0 <= by1 && ay1 >= by0 && az0 <= bz1 && az1 >= bz0

rebuildSahBvh :: SahBvh -> SahBvh
rebuildSahBvh bvh
  | V.null bvh.sbVolumes = bvh {sbRoot = Nothing}
  | otherwise = bvh {sbRoot = Just (buildNode bvh.sbVolumes)}
 where
  buildNode vols =
    let n = V.length vols
        step (b, cb, lu) v =
          let c = boxCenter v.cvAabb
           in (unionAabb b v.cvAabb, unionAabb cb (Aabb c c), lu .|. v.cvLayerMask)
        (bounds, cBounds, layerUnion) = V.foldl' step (emptyAabb, emptyAabb, 0) vols
     in if n <= maxLeafSize
          then SahLeaf bounds layerUnion vols
          else
            let parentArea = max 1e-6 (surfaceArea bounds)
                bestInit = (fromIntegral n :: Float, 0 :: Int, 0.0 :: Float, False)
                evalAxis best axis =
                  let cmin = axisVal axis cBounds.aabbMin
                      cmax = axisVal axis cBounds.aabbMax
                      spanA = cmax - cmin
                   in if spanA <= 1e-5
                        then best
                        else
                          let binIdx v =
                                let c = axisVal axis (boxCenter v.cvAabb)
                                    raw = floor (((c - cmin) / spanA) * fromIntegral sahBins) :: Int
                                 in max 0 (min (sahBins - 1) raw)
                              bins0 = V.replicate sahBins (emptyAabb, 0 :: Int)
                              accum bs v =
                                let bi = binIdx v
                                    (bb, bc) = fromMaybe (emptyAabb, 0) (bs V.!? bi)
                                 in bs V.// [(bi, (unionAabb bb v.cvAabb, bc + 1))]
                              bins = V.foldl' accum bins0 vols
                              evalSplit cur@(bCost, _, _, _) sp =
                                let agg (bAcc, cAcc) (bb, bc) =
                                      if bc > 0 then (unionAabb bAcc bb, cAcc + bc) else (bAcc, cAcc)
                                    (lb, lc) = V.foldl' agg (emptyAabb, 0) (V.take sp bins)
                                    (rb, rc) = V.foldl' agg (emptyAabb, 0) (V.drop sp bins)
                                 in if lc == 0 || rc == 0
                                      then cur
                                      else
                                        let cost =
                                              1.0
                                                + (surfaceArea lb * fromIntegral lc + surfaceArea rb * fromIntegral rc)
                                                  / parentArea
                                         in if cost < bCost
                                              then (cost, axis, cmin + spanA * (fromIntegral sp / fromIntegral sahBins), True)
                                              else cur
                           in foldl' evalSplit best [1 .. sahBins - 1]
                (_, bestAxis, bestSplitPos, found) = foldl' evalAxis bestInit [0, 1, 2]
             in if not found
                  then SahLeaf bounds layerUnion vols
                  else
                    let (ls0, rs0) =
                          V.partition (\v -> axisVal bestAxis (boxCenter v.cvAabb) < bestSplitPos) vols
                        (ls, rs) =
                          if V.null ls0 || V.null rs0
                            then V.splitAt (n `div` 2) vols
                            else (ls0, rs0)
                     in SahBranch bounds layerUnion (buildNode ls) (buildNode rs)

intersectRayAabb :: Vec3 -> Vec3 -> Aabb -> Maybe (Float, Vec3)
intersectRayAabb (Vec3 ox oy oz) (Vec3 dx dy dz) (Aabb (Vec3 x0 y0 z0) (Vec3 x1 y1 z1)) = do
  let inf = 1.0 / 0.0
  (t0, t1, n0) <- stepAxis 0 ox dx x0 x1 (-inf, inf, Vec3 0 1 0)
  (t2, t3, n1) <- stepAxis 1 oy dy y0 y1 (t0, t1, n0)
  (tMin, tMax, n2) <- stepAxis 2 oz dz z0 z1 (t2, t3, n1)
  if tMax >= 0.0 then Just (max 0.0 tMin, n2) else Nothing
 where
  axisNormal :: Int -> Float -> Vec3
  axisNormal 0 s = Vec3 s 0 0
  axisNormal 1 s = Vec3 0 s 0
  axisNormal _ s = Vec3 0 0 s
  stepAxis axis o d mn mx (tmin, tmax, norm)
    | abs d < 1e-6 = if o < mn || o > mx then Nothing else Just (tmin, tmax, norm)
    | otherwise =
        let inv = 1.0 / d
            raw1 = (mn - o) * inv
            raw2 = (mx - o) * inv
            (t1, t2, nSign) = if raw1 > raw2 then (raw2, raw1, 1.0) else (raw1, raw2, -1.0)
            (tmin', norm') = if t1 > tmin then (t1, axisNormal axis nSign) else (tmin, norm)
            tmax' = min tmax t2
         in if tmin' > tmax' then Nothing else Just (tmin', tmax', norm')

sahRaycast :: Vec3 -> Vec3 -> Float -> Word32 -> SahBvh -> Maybe RayHit
sahRaycast origin dir maxDist mask bvh = fst (sahRaycastWithStats origin dir maxDist mask bvh)

sahRaycastWithStats :: Vec3 -> Vec3 -> Float -> Word32 -> SahBvh -> (Maybe RayHit, Int)
sahRaycastWithStats origin dir maxDist mask bvh =
  let ndir = safeNormalize dir
      addV (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (ax + bx) (ay + by) (az + bz)
      scaleV s (Vec3 x y z) = Vec3 (x * s) (y * s) (z * s)
      testVol (best, vis) vol
        | vol.cvLayerMask .&. mask == 0 = (best, vis)
        | otherwise = case intersectRayAabb origin ndir vol.cvAabb of
            Just (t, n)
              | t >= 0.0 && t <= maxDist && maybe True (\b -> t < b.rhDistance) best ->
                  (Just (RayHit vol.cvEntity t (addV origin (scaleV t ndir)) n), vis)
            _ -> (best, vis)
      go (best, vis) node =
        let vis' = vis + 1
            limit = maybe maxDist (.rhDistance) best
         in if nodeLayers node .&. mask == 0
              then (best, vis')
              else case intersectRayAabb origin ndir (nodeBounds node) of
                Nothing -> (best, vis')
                Just (nt, _)
                  | nt > limit -> (best, vis')
                  | otherwise -> case node of
                      SahLeaf _ _ vols -> V.foldl' testVol (best, vis') vols
                      SahBranch _ _ l r ->
                        let inf = 1.0 / 0.0
                            tl = maybe inf fst (intersectRayAabb origin ndir (nodeBounds l))
                            tr = maybe inf fst (intersectRayAabb origin ndir (nodeBounds r))
                            (first, tFirst, second, tSecond) =
                              if tl <= tr then (l, tl, r, tr) else (r, tr, l, tl)
                            acc1@(best1, _) =
                              if tFirst <= limit then go (best, vis') first else (best, vis')
                            limit1 = maybe maxDist (.rhDistance) best1
                         in if tSecond <= limit1 then go acc1 second else acc1
   in case bvh.sbRoot of
        Nothing -> V.foldl' (\acc v -> let (b, vis) = testVol acc v in (b, vis + 1)) (Nothing, 0) bvh.sbVolumes
        Just root -> go (Nothing, 0) root

sahAabbOverlap :: Aabb -> Word32 -> SahBvh -> [CollisionVolume]
sahAabbOverlap query mask bvh =
  case bvh.sbRoot of
    Nothing ->
      [ v
      | v <- V.toList bvh.sbVolumes
      , v.cvLayerMask .&. mask /= 0
      , aabbsOverlap v.cvAabb query
      ]
    Just root -> go [] root
 where
  go acc node
    | nodeLayers node .&. mask == 0 || not (aabbsOverlap (nodeBounds node) query) = acc
    | otherwise = case node of
        SahLeaf _ _ vols ->
          V.foldl'
            (\xs v -> if v.cvLayerMask .&. mask /= 0 && aabbsOverlap v.cvAabb query then v : xs else xs)
            acc
            vols
        SahBranch _ _ l r -> go (go acc r) l

sahSphereOverlap :: Vec3 -> Float -> Word32 -> SahBvh -> [EntityId]
sahSphereOverlap (Vec3 cx cy cz) radius mask bvh =
  let q =
        Aabb
          (Vec3 (cx - radius) (cy - radius) (cz - radius))
          (Vec3 (cx + radius) (cy + radius) (cz + radius))
      rSq = radius * radius
      clamp v lo hi = max lo (min hi v)
      inside (CollisionVolume _ (Aabb (Vec3 x0 y0 z0) (Vec3 x1 y1 z1)) _) =
        let dx = cx - clamp cx x0 x1
            dy = cy - clamp cy y0 y1
            dz = cz - clamp cz z0 z1
         in dx * dx + dy * dy + dz * dz <= rSq
   in nub (sort [v.cvEntity | v <- sahAabbOverlap q mask bvh, inside v])
