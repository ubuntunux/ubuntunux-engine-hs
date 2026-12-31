-- | Analytical 2-Bone IK, foot grounding, and rear-hemisphere attenuated aim IK (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.Ik
  ( TwoBoneIkInput (..)
  , shortestArcQuat
  , solveTwoBoneIk
  , solveFootGroundIk
  , attenuateAimRearHemisphere
  , applyAimOffsetIk
  )
where

import Data.Maybe (fromMaybe)
import Data.Vector qualified as V
import Ubx.Core.Math
  ( Mat4 (..)
  , Quat (..)
  , Vec3 (..)
  , Vec4 (..)
  , eulerYzxToQuat
  , mat4Identity
  , mat4Inverse
  , mat4MulVec4
  , mat4ToQuat
  , normalizedDiffRadian
  , quatConjugate
  , quatFromAxisAngle
  , quatIdentity
  , quatMul
  , quatNormalize
  , safeNormalize
  , v3Add
  , v3Cross
  , v3Dot
  , v3Length
  , v3LengthSq
  , v3Scale
  , v3Sub
  )
import Ubx.Core.Schema (BoneLocalTrs (..))
import Ubx.Sim.Kits.Anim.Skeleton
  ( AnimationPose (..)
  , BoneDef (..)
  , SkeletonAsset (..)
  , evaluateSkinMatrices
  , lerpBoneTrs
  )

data TwoBoneIkInput = TwoBoneIkInput
  { tbiRootIdx :: !Int
  , tbiMidIdx :: !Int
  , tbiEndIdx :: !Int
  , tbiTargetModelPos :: !Vec3
  , tbiPoleDirModel :: !Vec3
  , tbiWeight :: !Float
  }
  deriving stock (Eq, Show)

matPos :: Mat4 -> Vec3
matPos m = Vec3 m.mCol3.v4x m.mCol3.v4y m.mCol3.v4z

matAt :: [Mat4] -> Int -> Maybe Mat4
matAt xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (m : _) -> Just m
      [] -> Nothing

shortestArcQuat :: Vec3 -> Vec3 -> Quat
shortestArcQuat fromDir toDir =
  let f = safeNormalize fromDir
      t = safeNormalize toDir
      d = max (-1.0) (min 1.0 (v3Dot f t))
   in if d > 0.99999
        then quatIdentity
        else
          if d < -0.99999
            then
              let orth = if abs f.v3x < 0.9 then Vec3 1 0 0 else Vec3 0 1 0
                  axis = safeNormalize (v3Cross f orth)
               in quatFromAxisAngle axis pi
            else
              let c = v3Cross f t
               in quatNormalize (Quat (1.0 + d) c.v3x c.v3y c.v3z)

setBoneRotSlerp :: Int -> Quat -> Float -> AnimationPose -> AnimationPose
setBoneRotSlerp idx targetQ w pose@(AnimationPose tfs) =
  case tfs V.!? idx of
    Nothing -> pose
    Just cur ->
      let next = lerpBoneTrs cur (cur {bltRotation = targetQ}) w
       in AnimationPose (tfs V.// [(idx, next)])

solveTwoBoneIk :: SkeletonAsset -> AnimationPose -> TwoBoneIkInput -> AnimationPose
solveTwoBoneIk skel pose inp =
  let w = max 0.0 (min 1.0 inp.tbiWeight)
   in if w <= 1e-5
        then pose
        else
          let (models, _) = evaluateSkinMatrices skel pose
           in case (matAt models inp.tbiRootIdx, matAt models inp.tbiMidIdx, matAt models inp.tbiEndIdx) of
                (Just mR, Just mM, Just mE) ->
                  let pR = matPos mR
                      pM = matPos mM
                      pE = matPos mE
                      lenA = max 1e-4 (v3Length (v3Sub pM pR))
                      lenB = max 1e-4 (v3Length (v3Sub pE pM))
                      toTarget = v3Sub inp.tbiTargetModelPos pR
                      dRaw = v3Length toTarget
                   in if dRaw <= 1e-5
                        then pose
                        else
                          let minD = abs (lenA - lenB) + 1e-4
                              maxD = lenA + lenB - 1e-4
                              d = max minD (min maxD dRaw)
                              tDir = v3Scale (1.0 / dRaw) toTarget
                              pOrtho0 = v3Sub inp.tbiPoleDirModel (v3Scale (v3Dot inp.tbiPoleDirModel tDir) tDir)
                              pOrtho1 =
                                if v3LengthSq pOrtho0 <= 1e-6
                                  then v3Sub (v3Sub pM pR) (v3Scale (v3Dot (v3Sub pM pR) tDir) tDir)
                                  else pOrtho0
                              pOrtho2 = if v3LengthSq pOrtho1 <= 1e-6 then Vec3 0 0 1 else pOrtho1
                              bendDir = safeNormalize pOrtho2
                              cosAlpha =
                                max (-1.0) (min 1.0 ((lenA * lenA + d * d - lenB * lenB) / (2.0 * lenA * d)))
                              sinAlpha = sqrt (max 0.0 (1.0 - cosAlpha * cosAlpha))
                              pMDes = v3Add pR (v3Add (v3Scale (lenA * cosAlpha) tDir) (v3Scale (lenA * sinAlpha) bendDir))
                              qDeltaR = shortestArcQuat (v3Sub pM pR) (v3Sub pMDes pR)
                              newRootModelQ = quatNormalize (quatMul qDeltaR (mat4ToQuat mR))
                              parentRQ =
                                fromMaybe quatIdentity $ do
                                  b <- skel.skaBones V.!? inp.tbiRootIdx
                                  pi' <- b.bdfParentIndex
                                  mat4ToQuat <$> matAt models pi'
                              newRootLocalQ = quatNormalize (quatMul (quatConjugate parentRQ) newRootModelQ)
                              pose1 = setBoneRotSlerp inp.tbiRootIdx newRootLocalQ w pose
                              (models2, _) = evaluateSkinMatrices skel pose1
                           in case (matAt models2 inp.tbiMidIdx, matAt models2 inp.tbiEndIdx) of
                                (Just mM2, Just mE2) ->
                                  let pM2 = matPos mM2
                                      pE2 = matPos mE2
                                      targetClamped = v3Add pR (v3Scale d tDir)
                                      qDeltaM = shortestArcQuat (v3Sub pE2 pM2) (v3Sub targetClamped pM2)
                                      newMidModelQ = quatNormalize (quatMul qDeltaM (mat4ToQuat mM2))
                                      parentMQ =
                                        fromMaybe quatIdentity $ do
                                          b <- skel.skaBones V.!? inp.tbiMidIdx
                                          pi' <- b.bdfParentIndex
                                          mat4ToQuat <$> matAt models2 pi'
                                      newMidLocalQ = quatNormalize (quatMul (quatConjugate parentMQ) newMidModelQ)
                                   in setBoneRotSlerp inp.tbiMidIdx newMidLocalQ w pose1
                                _ -> pose1
                _ -> pose

solveFootGroundIk ::
  SkeletonAsset ->
  AnimationPose ->
  Mat4 ->
  (Int, Int, Int) ->
  Vec3 ->
  Float ->
  Float ->
  Float ->
  AnimationPose
solveFootGroundIk skel pose ownerWorld (rIdx, mIdx, eIdx) poleDir groundY footOffsetY weight =
  let (models, _) = evaluateSkinMatrices skel pose
   in case matAt models eIdx of
        Nothing -> pose
        Just mEnd ->
          let Vec3 fx fy fz = matPos mEnd
              fw = mat4MulVec4 ownerWorld (Vec4 fx fy fz 1.0)
              invW = fromMaybe mat4Identity (mat4Inverse ownerWorld)
              tm = mat4MulVec4 invW (Vec4 fw.v4x (groundY + footOffsetY) fw.v4z 1.0)
           in solveTwoBoneIk
                skel
                pose
                (TwoBoneIkInput rIdx mIdx eIdx (Vec3 tm.v4x tm.v4y tm.v4z) poleDir weight)

attenuateAimRearHemisphere :: Vec3 -> Vec3 -> Float -> Float
attenuateAimRearHemisphere charFwd toTarget weight =
  let f = safeNormalize charFwd
      t = safeNormalize toTarget
      d = v3Dot f t
      factor = max 0.0 (min 1.0 ((d + 0.15) / 0.85))
   in max 0.0 (min 1.0 weight) * factor * factor

applyAimOffsetIk ::
  SkeletonAsset ->
  AnimationPose ->
  Int ->
  Vec3 ->
  Vec3 ->
  Float ->
  Float ->
  Float ->
  AnimationPose
applyAimOffsetIk skel pose@(AnimationPose tfs) boneIdx charFwd toTarget maxYaw maxPitch weight =
  let w = attenuateAimRearHemisphere charFwd toTarget weight
   in if w <= 1e-5 || boneIdx < 0 || boneIdx >= V.length tfs || boneIdx >= V.length skel.skaBones
        then pose
        else
          let f = safeNormalize charFwd
              t = safeNormalize toTarget
              yawF = atan2 f.v3x f.v3z
              yawT = atan2 t.v3x t.v3z
              yaw = max (-maxYaw) (min maxYaw (normalizedDiffRadian yawF yawT))
              clampUnit x = max (-1.0) (min 1.0 x)
              pitch = max (-maxPitch) (min maxPitch (asin (clampUnit t.v3y) - asin (clampUnit f.v3y)))
              qAim = eulerYzxToQuat (pitch * w) (yaw * w) 0.0
           in case tfs V.!? boneIdx of
                Nothing -> pose
                Just cur ->
                  let cur' = cur {bltRotation = quatNormalize (quatMul cur.bltRotation qAim)}
                   in AnimationPose (tfs V.// [(boneIdx, cur')])
