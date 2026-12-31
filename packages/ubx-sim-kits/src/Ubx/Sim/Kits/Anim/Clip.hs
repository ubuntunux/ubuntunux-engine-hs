-- | Deterministic 60 Hz animation clip sampler and playback cursor (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.Clip
  ( AnimChannel (..)
  , AnimClip (..)
  , AnimClipPlayer (..)
  , animClipFromSchema
  , remEuclidF
  , wrapClipTime
  , sampleClipAt
  , defaultAnimClipPlayer
  , resetAnimClipPlayer
  , advanceAnimClipPlayer
  , normalizedClipPhase
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Ubx.Core.Math
  ( Quat (..)
  , Vec3 (..)
  , Vec4 (..)
  , quatIdentity
  , quatNormalize
  , quatSlerp
  , v3Lerp
  )
import Ubx.Core.Schema (AnimChannelDto (..), AnimClipData (..), AnimEventMarker, BoneLocalTrs (..))
import Ubx.Sim.Kits.Anim.Skeleton (AnimationPose (..), SkeletonAsset, findBoneIndex, restPose)

data AnimChannel = AnimChannel
  { anchBoneName :: !Text
  , anchTimesSec :: !(Vector Float)
  , anchTranslations :: !(Vector Vec3)
  , anchRotationsXyzw :: !(Vector Vec4)
  , anchScales :: !(Vector Vec3)
  }
  deriving stock (Eq, Show)

data AnimClip = AnimClip
  { acClipId :: !Text
  , acDurationSec :: !Float
  , acFps :: !Float
  , acLooping :: !Bool
  , acRootBone :: !(Maybe Text)
  , acChannels :: ![AnimChannel]
  , acMarkers :: ![AnimEventMarker]
  }
  deriving stock (Eq, Show)

data AnimClipPlayer = AnimClipPlayer
  { acpClipTimeSec :: !Float
  , acpPrevTimeSec :: !Float
  , acpSpeed :: !Float
  , acpLooping :: !Bool
  , acpWrappedLastTick :: !Bool
  }
  deriving stock (Eq, Show)

animClipFromSchema :: AnimClipData -> AnimClip
animClipFromSchema dto =
  AnimClip
    { acClipId = dto.acdClipId
    , acDurationSec = max 0.0 dto.acdDurationSec
    , acFps = max 1.0 dto.acdFps
    , acLooping = dto.acdLooping
    , acRootBone = dto.acdRootBone
    , acChannels =
        [ AnimChannel
            { anchBoneName = c.acBoneName
            , anchTimesSec = V.fromList c.acTimesSec
            , anchTranslations = V.fromList c.acTranslations
            , anchRotationsXyzw = V.fromList c.acRotationsXyzw
            , anchScales = V.fromList c.acScales
            }
        | c <- dto.acdChannels
        ]
    , acMarkers = dto.acdMarkers
    }

remEuclidF :: Float -> Float -> Float
remEuclidF x m
  | m <= 1e-6 = 0.0
  | otherwise =
      let r = x - m * fromIntegral (floor (x / m) :: Int)
       in if r < 0.0 then r + m else if r >= m then r - m else r

wrapClipTime :: Float -> Float -> Bool -> Float
wrapClipTime timeSec durationSec looping
  | durationSec <= 1e-6 = 0.0
  | looping = remEuclidF timeSec durationSec
  | otherwise = max 0.0 (min durationSec timeSec)

findBracket :: Vector Float -> Float -> (Int, Int, Float)
findBracket times t
  | n <= 1 = (0, 0, 0.0)
  | t <= t0 = (0, 0, 0.0)
  | t >= tLast = (lastIdx, lastIdx, 0.0)
  | otherwise = go 0
 where
  n = V.length times
  lastIdx = n - 1
  t0 = fromMaybe 0.0 (times V.!? 0)
  tLast = fromMaybe 0.0 (times V.!? lastIdx)
  go i
    | i >= lastIdx = (lastIdx, lastIdx, 0.0)
    | otherwise =
        let ti = fromMaybe 0.0 (times V.!? i)
            tj = fromMaybe ti (times V.!? (i + 1))
         in if t <= tj
              then
                let dt = max 1e-6 (tj - ti)
                 in (i, i + 1, max 0.0 (min 1.0 ((t - ti) / dt)))
              else go (i + 1)

sampleVec3 :: Vector Float -> Vector Vec3 -> Float -> Maybe Vec3
sampleVec3 times vals t
  | V.null vals = Nothing
  | V.length vals == 1 = vals V.!? 0
  | otherwise = do
      let (i0, i1, alpha) = findBracket times t
          lastIdx = V.length vals - 1
      a <- vals V.!? min i0 lastIdx
      b <- vals V.!? min i1 lastIdx
      Just (v3Lerp a b alpha)

toQuat :: Vec4 -> Quat
toQuat (Vec4 x y z w) =
  let magSq = w * w + x * x + y * y + z * z
   in if magSq > 1e-12 then quatNormalize (Quat w x y z) else quatIdentity

sampleQuat :: Vector Float -> Vector Vec4 -> Float -> Maybe Quat
sampleQuat times vals t
  | V.null vals = Nothing
  | V.length vals == 1 = toQuat <$> (vals V.!? 0)
  | otherwise = do
      let (i0, i1, alpha) = findBracket times t
          lastIdx = V.length vals - 1
      qa <- toQuat <$> (vals V.!? min i0 lastIdx)
      qb <- toQuat <$> (vals V.!? min i1 lastIdx)
      Just (quatSlerp qa qb alpha)

sampleClipAt :: SkeletonAsset -> AnimClip -> Float -> AnimationPose
sampleClipAt skel clip timeSec =
  let AnimationPose base = restPose skel
      t = wrapClipTime timeSec clip.acDurationSec clip.acLooping
      applyCh vec ch = case findBoneIndex skel ch.anchBoneName of
        Nothing -> vec
        Just bi -> case vec V.!? bi of
          Nothing -> vec
          Just cur ->
            let cur' =
                  cur
                    { bltPosition = fromMaybe cur.bltPosition (sampleVec3 ch.anchTimesSec ch.anchTranslations t)
                    , bltRotation = fromMaybe cur.bltRotation (sampleQuat ch.anchTimesSec ch.anchRotationsXyzw t)
                    , bltScale = fromMaybe cur.bltScale (sampleVec3 ch.anchTimesSec ch.anchScales t)
                    }
             in vec V.// [(bi, cur')]
   in AnimationPose (foldl' applyCh base clip.acChannels)

defaultAnimClipPlayer :: AnimClipPlayer
defaultAnimClipPlayer = AnimClipPlayer 0.0 0.0 1.0 True False

resetAnimClipPlayer :: Bool -> AnimClipPlayer -> AnimClipPlayer
resetAnimClipPlayer looping p =
  p
    { acpClipTimeSec = 0.0
    , acpPrevTimeSec = 0.0
    , acpLooping = looping
    , acpWrappedLastTick = False
    }

advanceAnimClipPlayer :: Float -> Float -> AnimClipPlayer -> AnimClipPlayer
advanceAnimClipPlayer dtSec durationSec p
  | durationSec <= 1e-6 =
      p
        { acpPrevTimeSec = p.acpClipTimeSec
        , acpClipTimeSec = 0.0
        , acpWrappedLastTick = False
        }
  | otherwise =
      let next = p.acpClipTimeSec + dtSec * p.acpSpeed
       in if p.acpLooping
            then
              p
                { acpPrevTimeSec = p.acpClipTimeSec
                , acpClipTimeSec = remEuclidF next durationSec
                , acpWrappedLastTick = next >= durationSec
                }
            else
              p
                { acpPrevTimeSec = p.acpClipTimeSec
                , acpClipTimeSec = max 0.0 (min durationSec next)
                , acpWrappedLastTick = False
                }

normalizedClipPhase :: Float -> AnimClipPlayer -> Float
normalizedClipPhase durationSec p
  | durationSec <= 1e-6 = 0.0
  | otherwise = max 0.0 (min 1.0 (p.acpClipTimeSec / durationSec))
