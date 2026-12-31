-- | Layer 1 skeleton, pose, Master-Pose sync, retargeting & dynamic socket math (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.Skeleton
  ( BoneDef (..)
  , SkeletonAsset (..)
  , AnimationPose (..)
  , MasterPoseSync (..)
  , BoneSocketDef (..)
  , BoneSocketAttachment (..)
  , mkSkeletonAsset
  , skeletonFromSchema
  , findBoneIndex
  , restPose
  , lerpBoneTrs
  , lerpPose
  , evaluateSkinMatrices
  , retargetPoseRestDelta
  , hashPoseBlake3
  , emptyMasterPoseSync
  , updateMasterPoseSync
  , evaluateSocketWorldMatrix
  , yawQuat
  )
where

import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.IntSet qualified as IS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Ubx.Core.Ids (blake3Hex)
import Ubx.Core.Math
  ( Mat4
  , Quat (..)
  , Vec3 (..)
  , canonicalizeFloat
  , mat4Identity
  , mat4Mul
  , quatConjugate
  , quatFromAxisAngle
  , quatMul
  , quatNormalize
  , quatSlerp
  , v3Add
  , v3Lerp
  , v3Scale
  , v3Sub
  )
import Ubx.Core.Schema
  ( BoneDefDto (..)
  , BoneLocalTrs (..)
  , SkeletonData (..)
  , boneTrsToMat4
  , identityBoneTrs
  , maxSkinBones
  )

data BoneDef = BoneDef
  { bdfName :: !Text
  , bdfParentIndex :: !(Maybe Int)
  , bdfRestLocal :: !BoneLocalTrs
  , bdfInverseBind :: !Mat4
  , bdfIsUpperBody :: !Bool
  }
  deriving stock (Eq, Show)

data SkeletonAsset = SkeletonAsset
  { skaName :: !Text
  , skaBones :: !(Vector BoneDef)
  , skaBoneIndexByName :: !(Map Text Int)
  }
  deriving stock (Eq, Show)

newtype AnimationPose = AnimationPose
  { apLocalTransforms :: Vector BoneLocalTrs
  }
  deriving stock (Eq, Show)

data MasterPoseSync = MasterPoseSync
  { mpsModelMatrices :: ![Mat4]
  , mpsSkinMatrices :: ![Mat4]
  , mpsPrevSkinMatrices :: ![Mat4]
  }
  deriving stock (Eq, Show)

data BoneSocketDef = BoneSocketDef
  { bsdSocketName :: !Text
  , bsdBoneName :: !Text
  , bsdLocalOffset :: !BoneLocalTrs
  }
  deriving stock (Eq, Show)

data BoneSocketAttachment = BoneSocketAttachment
  { bsaSocketName :: !Text
  , bsaAssetId :: !Text
  }
  deriving stock (Eq, Show)

mkSkeletonAsset :: Text -> [BoneDef] -> SkeletonAsset
mkSkeletonAsset name bones =
  let capped = take maxSkinBones bones
      vec = V.fromList capped
      idxMap = Map.fromList [(b.bdfName, i) | (i, b) <- zip [0 ..] capped]
   in SkeletonAsset name vec idxMap

skeletonFromSchema :: SkeletonData -> SkeletonAsset
skeletonFromSchema sd =
  mkSkeletonAsset
    sd.skdName
    [ BoneDef b.bdName b.bdParentIndex b.bdRestLocal b.bdInverseBind b.bdIsUpperBody
    | b <- sd.skdBones
    ]

findBoneIndex :: SkeletonAsset -> Text -> Maybe Int
findBoneIndex skel name = Map.lookup name skel.skaBoneIndexByName

restPose :: SkeletonAsset -> AnimationPose
restPose skel = AnimationPose (V.map (.bdfRestLocal) skel.skaBones)

lerpBoneTrs :: BoneLocalTrs -> BoneLocalTrs -> Float -> BoneLocalTrs
lerpBoneTrs a b tRaw =
  let t = max 0.0 (min 1.0 tRaw)
   in BoneLocalTrs
        { bltPosition = v3Lerp a.bltPosition b.bltPosition t
        , bltRotation = quatSlerp a.bltRotation b.bltRotation t
        , bltScale = v3Lerp a.bltScale b.bltScale t
        }

lerpPose :: AnimationPose -> AnimationPose -> Float -> AnimationPose
lerpPose (AnimationPose as) (AnimationPose bs) t =
  AnimationPose (V.zipWith (\a b -> lerpBoneTrs a b t) as bs)

-- | Computes @(modelSpaceBoneMatrices, skinMatrices)@ via cycle-guarded parent traversal.
evaluateSkinMatrices :: SkeletonAsset -> AnimationPose -> ([Mat4], [Mat4])
evaluateSkinMatrices skel pose =
  let bones = skel.skaBones
      n = V.length bones
      locals =
        V.generate n $ \i ->
          boneTrsToMat4 $
            fromMaybe
              (maybe identityBoneTrs (.bdfRestLocal) (bones V.!? i))
              (pose.apLocalTransforms V.!? i)
      computeModel seen i
        | IS.member i seen = mat4Identity
        | otherwise =
            case (bones V.!? i, locals V.!? i) of
              (Just b, Just loc) ->
                case b.bdfParentIndex of
                  Just p | p >= 0 && p < n -> mat4Mul (computeModel (IS.insert i seen) p) loc
                  _ -> loc
              _ -> mat4Identity
      models = V.generate n (computeModel IS.empty)
      skins =
        [ mat4Mul m b.bdfInverseBind
        | (m, b) <- zip (V.toList models) (V.toList bones)
        ]
   in (V.toList models, skins)

-- | Rest-delta proportion-preserving retargeting from @srcSkel@ onto @dstSkel@.
retargetPoseRestDelta :: SkeletonAsset -> SkeletonAsset -> AnimationPose -> AnimationPose
retargetPoseRestDelta dstSkel srcSkel srcPose =
  AnimationPose $
    V.imap retargetOne dstSkel.skaBones
 where
  retargetOne _dstIdx dstBone =
    let dstRest = dstBone.bdfRestLocal
     in case findBoneIndex srcSkel dstBone.bdfName of
          Nothing -> dstRest
          Just srcIdx ->
            let srcRest = maybe dstRest (.bdfRestLocal) (srcSkel.skaBones V.!? srcIdx)
                srcCur = fromMaybe srcRest (srcPose.apLocalTransforms V.!? srcIdx)
                qDelta = quatMul (quatConjugate srcRest.bltRotation) srcCur.bltRotation
                dstRot = quatNormalize (quatMul dstRest.bltRotation qDelta)
                dstPos = case dstBone.bdfParentIndex of
                  Nothing ->
                    let srcH = max 0.25 (abs srcRest.bltPosition.v3y)
                        dstH = max 0.25 (abs dstRest.bltPosition.v3y)
                        ratio = dstH / srcH
                     in v3Add dstRest.bltPosition (v3Scale ratio (v3Sub srcCur.bltPosition srcRest.bltPosition))
                  Just _ -> dstRest.bltPosition
             in dstRest {bltPosition = dstPos, bltRotation = dstRot}

hashPoseBlake3 :: AnimationPose -> Text
hashPoseBlake3 (AnimationPose tfs) =
  blake3Hex . BL.toStrict . BB.toLazyByteString $ V.foldl' step mempty tfs
 where
  f32 = BB.floatLE . canonicalizeFloat
  step acc (BoneLocalTrs (Vec3 px py pz) (Quat qw qx qy qz) (Vec3 sx sy sz)) =
    acc
      <> f32 px
      <> f32 py
      <> f32 pz
      <> f32 qx
      <> f32 qy
      <> f32 qz
      <> f32 qw
      <> f32 sx
      <> f32 sy
      <> f32 sz

emptyMasterPoseSync :: MasterPoseSync
emptyMasterPoseSync = MasterPoseSync [] [] []

updateMasterPoseSync :: SkeletonAsset -> AnimationPose -> MasterPoseSync -> MasterPoseSync
updateMasterPoseSync skel pose prev =
  let (models, skins) = evaluateSkinMatrices skel pose
      prevSkins = if null prev.mpsSkinMatrices then skins else prev.mpsSkinMatrices
   in MasterPoseSync models skins prevSkins

evaluateSocketWorldMatrix :: Mat4 -> SkeletonAsset -> [Mat4] -> BoneSocketDef -> Maybe Mat4
evaluateSocketWorldMatrix ownerWorld skel modelMats sock = do
  boneIdx <- findBoneIndex skel sock.bsdBoneName
  boneModel <- case drop boneIdx modelMats of
    (m : _) -> Just m
    [] -> Nothing
  Just (mat4Mul (mat4Mul ownerWorld boneModel) (boneTrsToMat4 sock.bsdLocalOffset))

yawQuat :: Float -> Quat
yawQuat = quatFromAxisAngle (Vec3 0 1 0)
