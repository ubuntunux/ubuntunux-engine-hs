-- | Deterministic root-motion delta extraction & planted-foot skate measurement (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.RootMotion
  ( RootMotionDelta (..)
  , extractRootMotionDelta
  , stripRootMotionXz
  , measureFootSkateCmPerSec
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector qualified as V
import Ubx.Core.Math
  ( Vec3 (..)
  , decomposePitchYawRollYzx
  , normalizedDiffRadian
  , quatToMat4
  , v3Add
  , v3Sub
  , v3Zero
  )
import Ubx.Core.Schema (BoneLocalTrs (..), identityBoneTrs)
import Ubx.Sim.Kits.Anim.Clip (AnimClip (..), sampleClipAt)
import Ubx.Sim.Kits.Anim.Skeleton
  ( AnimationPose (..)
  , BoneDef (..)
  , SkeletonAsset (..)
  , findBoneIndex
  )

data RootMotionDelta = RootMotionDelta
  { rmdTranslationDelta :: !Vec3
  , rmdYawDeltaRad :: !Float
  }
  deriving stock (Eq, Show)

rootYawOf :: AnimationPose -> Int -> Float
rootYawOf (AnimationPose tfs) idx =
  let tf = fromMaybe identityBoneTrs (tfs V.!? idx)
      Vec3 _ yaw _ = decomposePitchYawRollYzx (quatToMat4 tf.bltRotation)
   in yaw

rootPosOf :: AnimationPose -> Int -> Vec3
rootPosOf (AnimationPose tfs) idx =
  let tf = fromMaybe identityBoneTrs (tfs V.!? idx)
   in tf.bltPosition

extractRootMotionDelta ::
  SkeletonAsset ->
  AnimClip ->
  Float ->
  Float ->
  Bool ->
  RootMotionDelta
extractRootMotionDelta skel clip prevTimeSec currTimeSec wrapped =
  let rootName = fromMaybe "root" clip.acRootBone
   in case findBoneIndex skel rootName of
        Nothing -> RootMotionDelta v3Zero 0.0
        Just rIdx ->
          let pPrev = sampleClipAt skel clip prevTimeSec
              pCurr = sampleClipAt skel clip currTimeSec
           in if wrapped && clip.acDurationSec > 1e-6
                then
                  let pEnd = sampleClipAt skel clip (clip.acDurationSec - 1e-5)
                      pStart = sampleClipAt skel clip 0.0
                      dPos =
                        v3Add
                          (v3Sub (rootPosOf pEnd rIdx) (rootPosOf pPrev rIdx))
                          (v3Sub (rootPosOf pCurr rIdx) (rootPosOf pStart rIdx))
                      dYaw =
                        normalizedDiffRadian (rootYawOf pPrev rIdx) (rootYawOf pEnd rIdx)
                          + normalizedDiffRadian (rootYawOf pStart rIdx) (rootYawOf pCurr rIdx)
                   in RootMotionDelta dPos dYaw
                else
                  RootMotionDelta
                    (v3Sub (rootPosOf pCurr rIdx) (rootPosOf pPrev rIdx))
                    (normalizedDiffRadian (rootYawOf pPrev rIdx) (rootYawOf pCurr rIdx))

stripRootMotionXz :: SkeletonAsset -> Text -> AnimationPose -> AnimationPose
stripRootMotionXz skel rootBoneName pose@(AnimationPose tfs) =
  case findBoneIndex skel rootBoneName of
    Nothing -> pose
    Just idx -> case (skel.skaBones V.!? idx, tfs V.!? idx) of
      (Just bone, Just cur) ->
        let restPos = bone.bdfRestLocal.bltPosition
            p = cur.bltPosition
            cur' = cur {bltPosition = Vec3 restPos.v3x p.v3y restPos.v3z}
         in AnimationPose (tfs V.// [(idx, cur')])
      _ -> pose

measureFootSkateCmPerSec :: [Vec3] -> [Bool] -> Float -> Float
measureFootSkateCmPerSec positions grounded fixedDtSec
  | fixedDtSec <= 1e-6 = 0.0
  | otherwise =
      let pairs = zip positions grounded
          go _ !sumCmS !cnt [] = if cnt > 0 then sumCmS / fromIntegral cnt else 0.0
          go (pPrev, gPrev) !sumCmS !cnt ((pCur, gCur) : rest) =
            if gPrev && gCur
              then
                let d = v3Sub pCur pPrev
                    horizM = sqrt (d.v3x * d.v3x + d.v3z * d.v3z)
                 in go (pCur, gCur) (sumCmS + (horizM / fixedDtSec) * 100.0) (cnt + 1 :: Int) rest
              else go (pCur, gCur) sumCmS cnt rest
       in case pairs of
            (firstPair : more) -> go firstPair 0.0 0 more
            [] -> 0.0
