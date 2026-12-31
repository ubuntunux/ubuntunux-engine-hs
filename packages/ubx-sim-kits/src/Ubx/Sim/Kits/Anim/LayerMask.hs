-- | Bone layer masks, upper/lower-body overrides, and additive pose layers (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.LayerMask
  ( BoneLayerMask (..)
  , fullBodyMask
  , upperBodyMask
  , subtreeBoneMask
  , blendUpperLowerBody
  , applyMaskedOverride
  , applyAdditiveLayer
  )
where

import Data.IntSet qualified as IS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Ubx.Core.Math
  ( quatConjugate
  , quatIdentity
  , quatMul
  , quatNormalize
  , quatSlerp
  , v3Add
  , v3Scale
  , v3Sub
  )
import Ubx.Core.Schema (BoneLocalTrs (..))
import Ubx.Sim.Kits.Anim.Skeleton
  ( AnimationPose (..)
  , BoneDef (..)
  , SkeletonAsset (..)
  , findBoneIndex
  , lerpBoneTrs
  )

newtype BoneLayerMask = BoneLayerMask
  { blmWeights :: Vector Float
  }
  deriving stock (Eq, Show)

fullBodyMask :: SkeletonAsset -> BoneLayerMask
fullBodyMask skel = BoneLayerMask (V.replicate (V.length skel.skaBones) 1.0)

upperBodyMask :: SkeletonAsset -> BoneLayerMask
upperBodyMask skel =
  BoneLayerMask (V.map (\b -> if b.bdfIsUpperBody then 1.0 else 0.0) skel.skaBones)

-- | Cycle-safe ancestor check so subtree masks are independent of bone ordering.
subtreeBoneMask :: SkeletonAsset -> Text -> BoneLayerMask
subtreeBoneMask skel rootBoneName =
  let bones = skel.skaBones
      n = V.length bones
   in case findBoneIndex skel rootBoneName of
        Nothing -> BoneLayerMask (V.replicate n 0.0)
        Just rootIdx ->
          let isDescendant seen i
                | i == rootIdx = True
                | IS.member i seen = False
                | otherwise = case bones V.!? i of
                    Just b -> case b.bdfParentIndex of
                      Just p | p >= 0 && p < n -> isDescendant (IS.insert i seen) p
                      _ -> False
                    Nothing -> False
           in BoneLayerMask (V.generate n (\i -> if isDescendant IS.empty i then 1.0 else 0.0))

blendUpperLowerBody :: SkeletonAsset -> AnimationPose -> AnimationPose -> Float -> AnimationPose
blendUpperLowerBody skel lower upper =
  applyMaskedOverride lower upper (upperBodyMask skel)

applyMaskedOverride :: AnimationPose -> AnimationPose -> BoneLayerMask -> Float -> AnimationPose
applyMaskedOverride (AnimationPose base) (AnimationPose overlay) (BoneLayerMask ws) weight =
  let wg = max 0.0 (min 1.0 weight)
   in AnimationPose $
        V.imap
          ( \i dst ->
              let bw = fromMaybe 0.0 (ws V.!? i) * wg
               in if bw > 1e-5
                    then case overlay V.!? i of
                      Just ov -> lerpBoneTrs dst ov (max 0.0 (min 1.0 bw))
                      Nothing -> dst
                    else dst
          )
          base

applyAdditiveLayer ::
  AnimationPose ->
  AnimationPose ->
  AnimationPose ->
  BoneLayerMask ->
  Float ->
  AnimationPose
applyAdditiveLayer (AnimationPose base) (AnimationPose additive) (AnimationPose reference) (BoneLayerMask ws) weight =
  let wg = max 0.0 (min 1.0 weight)
   in AnimationPose $
        V.imap
          ( \i dst ->
              let bw = max 0.0 (min 1.0 (fromMaybe 0.0 (ws V.!? i) * wg))
               in if bw <= 1e-5
                    then dst
                    else case (additive V.!? i, reference V.!? i) of
                      (Just addTf, Just refTf) ->
                        let posDelta = v3Scale bw (v3Sub addTf.bltPosition refTf.bltPosition)
                            qDelta = quatNormalize (quatMul (quatConjugate refTf.bltRotation) addTf.bltRotation)
                            qScaled = quatSlerp quatIdentity qDelta bw
                            scaleDelta = v3Scale bw (v3Sub addTf.bltScale refTf.bltScale)
                         in BoneLocalTrs
                              { bltPosition = v3Add dst.bltPosition posDelta
                              , bltRotation = quatNormalize (quatMul dst.bltRotation qScaled)
                              , bltScale = v3Add dst.bltScale scaleDelta
                              }
                      _ -> dst
          )
          base
