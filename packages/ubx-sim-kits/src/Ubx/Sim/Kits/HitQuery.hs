-- | 3D bone-capsule overlap & weapon-socket swept hit queries (`Phase 8-C`).
module Ubx.Sim.Kits.HitQuery
  ( BoneCapsuleHitbox (..)
  , Capsule3d (..)
  , HitFilterSet
  , emptyHitFilterSet
  , clearHitFilterSet
  , hitFilterContains
  , tryRegisterHit
  , hitFilterSize
  , HitQueryResult (..)
  , closestPointsSegmentsDistSq
  , capsuleVsCapsuleOverlap
  , weaponCapsuleFromSocketMatrix
  , sweepWeaponCapsule
  )
where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math
  ( Mat4
  , Vec3 (..)
  , Vec4 (..)
  , mat4MulVec4
  , safeNormalize
  , v3Add
  , v3Dot
  , v3LengthSq
  , v3Lerp
  , v3Scale
  , v3Sub
  )

data BoneCapsuleHitbox = BoneCapsuleHitbox
  { bchEntity :: !EntityId
  , bchBoneName :: !Text
  , bchStart :: !Vec3
  , bchEnd :: !Vec3
  , bchRadius :: !Float
  }
  deriving stock (Eq, Show)

data Capsule3d = Capsule3d
  { c3dStart :: !Vec3
  , c3dEnd :: !Vec3
  , c3dRadius :: !Float
  }
  deriving stock (Eq, Show)

newtype HitFilterSet = HitFilterSet (Set EntityId)
  deriving stock (Eq, Show)

emptyHitFilterSet :: HitFilterSet
emptyHitFilterSet = HitFilterSet Set.empty

clearHitFilterSet :: HitFilterSet -> HitFilterSet
clearHitFilterSet _ = emptyHitFilterSet

hitFilterContains :: EntityId -> HitFilterSet -> Bool
hitFilterContains eid (HitFilterSet s) = Set.member eid s

tryRegisterHit :: EntityId -> HitFilterSet -> (Bool, HitFilterSet)
tryRegisterHit eid (HitFilterSet s)
  | Set.member eid s = (False, HitFilterSet s)
  | otherwise = (True, HitFilterSet (Set.insert eid s))

hitFilterSize :: HitFilterSet -> Int
hitFilterSize (HitFilterSet s) = Set.size s

data HitQueryResult = HitQueryResult
  { hqrTarget :: !EntityId
  , hqrBoneName :: !Text
  , hqrHitPoint :: !Vec3
  , hqrHitNormal :: !Vec3
  , hqrSweepT :: !Float
  }
  deriving stock (Eq, Show)

-- | Returns @(distSq, s, t)@ for closest points on segments @[p1,q1]@ and @[p2,q2]@.
closestPointsSegmentsDistSq :: Vec3 -> Vec3 -> Vec3 -> Vec3 -> (Float, Float, Float)
closestPointsSegmentsDistSq p1 q1 p2 q2 =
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
   in (v3Dot diff diff, s, t)

capsuleVsCapsuleOverlap :: Capsule3d -> Capsule3d -> Maybe (Vec3, Vec3)
capsuleVsCapsuleOverlap a b =
  let (distSq, s, t) = closestPointsSegmentsDistSq a.c3dStart a.c3dEnd b.c3dStart b.c3dEnd
      rSum = max 0.0 a.c3dRadius + max 0.0 b.c3dRadius
   in if distSq <= rSum * rSum
        then
          let pa = v3Add a.c3dStart (v3Scale s (v3Sub a.c3dEnd a.c3dStart))
              pb = v3Add b.c3dStart (v3Scale t (v3Sub b.c3dEnd b.c3dStart))
              n0 = safeNormalize (v3Sub pa pb)
              n = if v3LengthSq n0 > 1e-6 then n0 else Vec3 0 1 0
           in Just (v3Scale 0.5 (v3Add pa pb), n)
        else Nothing

weaponCapsuleFromSocketMatrix :: Mat4 -> Vec3 -> Vec3 -> Float -> Capsule3d
weaponCapsuleFromSocketMatrix socketWorld (Vec3 sx sy sz) (Vec3 ex ey ez) radius =
  let rs = mat4MulVec4 socketWorld (Vec4 sx sy sz 1.0)
      re = mat4MulVec4 socketWorld (Vec4 ex ey ez 1.0)
   in Capsule3d (Vec3 rs.v4x rs.v4y rs.v4z) (Vec3 re.v4x re.v4y re.v4z) radius

sweepWeaponCapsule ::
  Capsule3d ->
  Capsule3d ->
  [BoneCapsuleHitbox] ->
  EntityId ->
  Int ->
  HitFilterSet ->
  ([HitQueryResult], HitFilterSet)
sweepWeaponCapsule prevCap currCap hurtboxes attacker substeps filter0 =
  let steps = max 1 substeps
      stepSub (hits, flt) i =
        let alpha = fromIntegral i / fromIntegral steps
            cap =
              Capsule3d
                (v3Lerp prevCap.c3dStart currCap.c3dStart alpha)
                (v3Lerp prevCap.c3dEnd currCap.c3dEnd alpha)
                (prevCap.c3dRadius + (currCap.c3dRadius - prevCap.c3dRadius) * alpha)
            checkHb (hs, f) hb
              | hb.bchEntity == attacker || hitFilterContains hb.bchEntity f = (hs, f)
              | otherwise = case capsuleVsCapsuleOverlap cap (Capsule3d hb.bchStart hb.bchEnd hb.bchRadius) of
                  Nothing -> (hs, f)
                  Just (pt, norm) ->
                    let (ok, f') = tryRegisterHit hb.bchEntity f
                     in if ok
                          then (HitQueryResult hb.bchEntity hb.bchBoneName pt norm alpha : hs, f')
                          else (hs, f')
         in foldl' checkHb (hits, flt) hurtboxes
      (revHits, fltFinal) = foldl' stepSub ([], filter0) [0 .. steps]
   in (reverse revHits, fltFinal)
