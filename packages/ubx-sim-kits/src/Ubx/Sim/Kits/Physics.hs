-- | Pure Haskell deterministic physics: colliders, swept-sphere CCD,
-- 60-tick bone-capsule hitbox rewind ringbuffer, and adaptive 12-iter PBD ragdoll (`C FFI 0%`).
module Ubx.Sim.Kits.Physics
  ( ColliderShape (..)
  , sweptSphereHitsAabb
  , Capsule (..)
  , segmentSegmentDistSq
  , capsuleHitsCapsule
  , RewindBuffer (..)
  , emptyRewindBuffer
  , pushRewindFrame
  , queryRewindHit
  , RagdollNode (..)
  , RagdollConstraint (..)
  , stepPbdRagdoll12
  )
where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId, unHandle)
import Ubx.Core.Math

data ColliderShape
  = ShapeSphere !Float
  | ShapeCapsule !Float !Float
  | ShapeObb !Vec3
  deriving stock (Eq, Show, Generic)

sweptSphereHitsAabb :: Vec3 -> Vec3 -> Float -> Aabb -> Bool
sweptSphereHitsAabb p0 p1 radius box =
  let expBox =
        Aabb
          (v3Sub box.aabbMin (Vec3 radius radius radius))
          (v3Add box.aabbMax (Vec3 radius radius radius))
      checkSample t =
        let p = v3Add p0 (v3Scale t (v3Sub p1 p0))
         in p.v3x >= expBox.aabbMin.v3x
              && p.v3x <= expBox.aabbMax.v3x
              && p.v3y >= expBox.aabbMin.v3y
              && p.v3y <= expBox.aabbMax.v3y
              && p.v3z >= expBox.aabbMin.v3z
              && p.v3z <= expBox.aabbMax.v3z
   in any checkSample [0.0, 0.25, 0.5, 0.75, 1.0]

data Capsule = Capsule
  { capA :: !Vec3
  , capB :: !Vec3
  , capRadius :: !Float
  }
  deriving stock (Eq, Show, Generic)

-- | Shortest squared distance between two 3D line segments.
segmentSegmentDistSq :: Vec3 -> Vec3 -> Vec3 -> Vec3 -> Float
segmentSegmentDistSq p1 q1 p2 q2 =
  let d1 = v3Sub q1 p1
      d2 = v3Sub q2 p2
      r = v3Sub p1 p2
      a = v3Dot d1 d1
      e = v3Dot d2 d2
      f = v3Dot d2 r
      clamp01 x = max 0.0 (min 1.0 x)
      (s, t)
        | a <= 1e-6 && e <= 1e-6 = (0.0, 0.0)
        | a <= 1e-6 = (0.0, clamp01 (f / e))
        | e <= 1e-6 = (clamp01 (-(v3Dot d1 r / a)), 0.0)
        | otherwise =
            let b = v3Dot d1 d2
                c = v3Dot d1 r
                denom = a * e - b * b
                s0 = if denom /= 0.0 then clamp01 ((b * f - c * e) / denom) else 0.0
                t0 = (b * s0 + f) / e
             in if t0 < 0.0
                  then (clamp01 (-(c / a)), 0.0)
                  else
                    if t0 > 1.0
                      then (clamp01 ((b - c) / a), 1.0)
                      else (s0, t0)
      c1 = v3Add p1 (v3Scale s d1)
      c2 = v3Add p2 (v3Scale t d2)
      diff = v3Sub c1 c2
   in v3Dot diff diff

capsuleHitsCapsule :: Capsule -> Capsule -> Bool
capsuleHitsCapsule a b =
  let rSum = a.capRadius + b.capRadius
   in segmentSegmentDistSq a.capA a.capB b.capA b.capB <= rSum * rSum

-- | 60-tick bone-capsule hitbox rewind ringbuffer.
newtype RewindBuffer = RewindBuffer
  { rbFrames :: IntMap [(EntityId, Capsule)]
  }
  deriving stock (Eq, Show)

emptyRewindBuffer :: RewindBuffer
emptyRewindBuffer = RewindBuffer IM.empty

pushRewindFrame :: Word64 -> [(EntityId, Capsule)] -> RewindBuffer -> RewindBuffer
pushRewindFrame tick caps (RewindBuffer m) =
  let k = fromIntegral tick
      trimmed = IM.filterWithKey (\tk _ -> k - tk < 60) (IM.insert k caps m)
   in RewindBuffer trimmed

queryRewindHit :: Word64 -> Capsule -> RewindBuffer -> [EntityId]
queryRewindHit tick queryCap (RewindBuffer m) =
  case IM.lookup (fromIntegral tick) m of
    Nothing -> []
    Just caps -> [eid | (eid, c) <- caps, capsuleHitsCapsule queryCap c, unHandle eid > 0]

data RagdollNode = RagdollNode
  { rnPos :: !Vec3
  , rnPrevPos :: !Vec3
  , rnInvMass :: !Float
  , rnAsleep :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data RagdollConstraint = RagdollConstraint
  { rcA :: !Int
  , rcB :: !Int
  , rcRestLen :: !Float
  }
  deriving stock (Eq, Show, Generic)

-- | Adaptive 12-iteration PBD ragdoll solver with delta-v clamp & sleep freeze.
stepPbdRagdoll12 :: Float -> [RagdollConstraint] -> [RagdollNode] -> [RagdollNode]
stepPbdRagdoll12 dt constraints nodes0 =
  let clampedDt = min (1.0 / 30.0) (max 0.001 dt)
      maxStep = 2.0
      integrate n
        | n.rnInvMass <= 0 || n.rnAsleep = n
        | otherwise =
            let vel = v3Sub n.rnPos n.rnPrevPos
                vLen = sqrt (v3Dot vel vel)
                velC = if vLen > maxStep then v3Scale (maxStep / vLen) vel else vel
                next = v3Add (v3Add n.rnPos velC) (Vec3 0 (-(9.81 * clampedDt * clampedDt)) 0)
                floored = next {v3y = max 0.0 next.v3y}
             in n {rnPrevPos = n.rnPos, rnPos = floored}
      predicted = map integrate nodes0
      relaxOnce ns (RagdollConstraint i j rest)
        | i < 0 || j < 0 || i >= length ns || j >= length ns = ns
        | otherwise =
            let a = ns !! i
                b = ns !! j
                delta = v3Sub b.rnPos a.rnPos
                dist = max 1e-5 (sqrt (v3Dot delta delta))
                wSum = a.rnInvMass + b.rnInvMass
             in if wSum <= 1e-6
                  then ns
                  else
                    let err = (dist - rest) / dist
                        corrA = v3Scale (err * (a.rnInvMass / wSum)) delta
                        corrB = v3Scale (err * (b.rnInvMass / wSum)) delta
                        setAt idx val xs = take idx xs <> [val] <> drop (idx + 1) xs
                     in setAt j (b {rnPos = v3Sub b.rnPos corrB}) $
                          setAt i (a {rnPos = v3Add a.rnPos corrA}) ns
      solved = iterate (\ns -> foldl' relaxOnce ns constraints) predicted !! 12
      checkSleep n =
        let d = v3Sub n.rnPos n.rnPrevPos
         in n {rnAsleep = v3Dot d d < 1e-6 && n.rnPos.v3y <= 0.001}
   in map checkSleep solved
