-- | Additive-Only skeletal animation data-transfer schemas (`Phase 8-A`),
-- mirroring `ubuntunux_asset_manager/crates/core_schema/src/anim.rs` 1:1.
module Ubx.Core.Schema.AnimDocs
  ( BoneLocalTrs (..)
  , identityBoneTrs
  , boneTrsToMat4
  , BoneDefDto (..)
  , SkeletonData (..)
  , AnimChannelDto (..)
  , AnimEventMarker (..)
  , AnimClipData (..)
  , AnimSidecarDto (..)
  , parseAnimSidecarDto
  , evaluateRestSkinMatrices
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , eitherDecodeStrict'
  , object
  , withObject
  , (.!=)
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.ByteString (ByteString)
import Data.IntSet qualified as IS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( Mat4
  , Quat (..)
  , Vec3 (..)
  , Vec4
  , mat4FromScale
  , mat4FromTranslation
  , mat4Identity
  , mat4Mul
  , quatIdentity
  , quatToMat4
  )

-- | Local TRS transform for a skeleton bone in LH Y-Up coordinates.
data BoneLocalTrs = BoneLocalTrs
  { bltPosition :: !Vec3
  , bltRotation :: !Quat
  , bltScale :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance NFData BoneLocalTrs

instance ToJSON BoneLocalTrs where
  toJSON tr =
    object
      [ "position" .= tr.bltPosition
      , "rotation" .= tr.bltRotation
      , "scale" .= tr.bltScale
      ]

instance FromJSON BoneLocalTrs where
  parseJSON = withObject "BoneLocalTrs" $ \o ->
    BoneLocalTrs
      <$> o .:? "position" .!= Vec3 0 0 0
      <*> o .:? "rotation" .!= quatIdentity
      <*> o .:? "scale" .!= Vec3 1 1 1

identityBoneTrs :: BoneLocalTrs
identityBoneTrs = BoneLocalTrs (Vec3 0 0 0) quatIdentity (Vec3 1 1 1)

boneTrsToMat4 :: BoneLocalTrs -> Mat4
boneTrsToMat4 tr =
  mat4Mul
    (mat4FromTranslation tr.bltPosition)
    (mat4Mul (quatToMat4 tr.bltRotation) (mat4FromScale tr.bltScale))

-- | Bone hierarchy entry exported from glTF @skins[0]@ (LH Y-Up, similarity-converted).
data BoneDefDto = BoneDefDto
  { bdName :: !Text
  , bdParentIndex :: !(Maybe Int)
  , bdRestLocal :: !BoneLocalTrs
  , bdInverseBind :: !Mat4
  , bdIsUpperBody :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance NFData BoneDefDto

-- | Complete skeleton asset descriptor (@<= 65@ bones for GPU palette compatibility).
data SkeletonData = SkeletonData
  { skdSchemaVersion :: !Int
  , skdName :: !Text
  , skdBones :: ![BoneDefDto]
  }
  deriving stock (Eq, Show, Generic)

instance NFData SkeletonData

-- | Per-bone TRS keyframe channel inside an 'AnimClipData'.
data AnimChannelDto = AnimChannelDto
  { acBoneName :: !Text
  , acTimesSec :: ![Float]
  , acTranslations :: ![Vec3]
  , acRotationsXyzw :: ![Vec4]
  , acScales :: ![Vec3]
  }
  deriving stock (Eq, Show, Generic)

instance NFData AnimChannelDto

-- | Timeline event marker (instant when @duration_sec == 0.0@, ranged when @> 0.0@).
data AnimEventMarker = AnimEventMarker
  { aemName :: !Text
  , aemTag :: !Text
  , aemTimeSec :: !Float
  , aemDurationSec :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData AnimEventMarker

instance ToJSON AnimEventMarker where
  toJSON m =
    object
      [ "name" .= m.aemName
      , "tag" .= m.aemTag
      , "time_sec" .= m.aemTimeSec
      , "duration_sec" .= m.aemDurationSec
      ]

instance FromJSON AnimEventMarker where
  parseJSON = withObject "AnimEventMarker" $ \o ->
    AnimEventMarker
      <$> o .: "name"
      <*> o .: "tag"
      <*> o .: "time_sec"
      <*> o .:? "duration_sec" .!= 0.0

-- | Shared or embedded animation clip decoded from glTF (+ optional @.anim.json@ sidecar).
data AnimClipData = AnimClipData
  { acdSchemaVersion :: !Int
  , acdClipId :: !Text
  , acdDurationSec :: !Float
  , acdFps :: !Float
  , acdLooping :: !Bool
  , acdRootBone :: !(Maybe Text)
  , acdChannels :: ![AnimChannelDto]
  , acdMarkers :: ![AnimEventMarker]
  }
  deriving stock (Eq, Show, Generic)

instance NFData AnimClipData

-- | Sidecar JSON metadata (@.anim.json@) overriding clip defaults and supplying markers.
data AnimSidecarDto = AnimSidecarDto
  { asdClipId :: !(Maybe Text)
  , asdFps :: !(Maybe Float)
  , asdLooping :: !(Maybe Bool)
  , asdRootBone :: !(Maybe Text)
  , asdMarkers :: ![AnimEventMarker]
  }
  deriving stock (Eq, Show, Generic)

instance NFData AnimSidecarDto

instance FromJSON AnimSidecarDto where
  parseJSON = withObject "AnimSidecarDto" $ \o ->
    AnimSidecarDto
      <$> o .:? "clip_id"
      <*> o .:? "fps"
      <*> o .:? "looping"
      <*> o .:? "root_bone"
      <*> o .:? "markers" .!= []

parseAnimSidecarDto :: ByteString -> Either Text AnimSidecarDto
parseAnimSidecarDto bs = either (Left . T.pack) Right (eitherDecodeStrict' bs)

-- | Evaluates rest-pose @(worldMatrices, skinMatrices)@ via cycle-guarded parent traversal.
evaluateRestSkinMatrices :: SkeletonData -> ([Mat4], [Mat4])
evaluateRestSkinMatrices skel =
  let boneVec = V.fromList skel.skdBones
      localVec = V.map (boneTrsToMat4 . (.bdRestLocal)) boneVec
      n = V.length boneVec
      computeWorld seen i
        | IS.member i seen = mat4Identity
        | otherwise =
            case (boneVec V.!? i, localVec V.!? i) of
              (Just b, Just loc) ->
                case b.bdParentIndex of
                  Just p | p >= 0 && p < n -> mat4Mul (computeWorld (IS.insert i seen) p) loc
                  _ -> loc
              _ -> mat4Identity
      worlds = [computeWorld IS.empty i | i <- [0 .. n - 1]]
      skins = zipWith (\w b -> mat4Mul w b.bdInverseBind) worlds skel.skdBones
   in (worlds, skins)
