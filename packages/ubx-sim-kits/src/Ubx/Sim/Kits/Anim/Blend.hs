-- | Crossfade transitions and phase-synchronized 1D/2D blend spaces (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.Blend
  ( CrossfadeState (..)
  , defaultCrossfadeState
  , startCrossfade
  , stepCrossfade
  , crossfadeWeight
  , blendCrossfade
  , BlendSpace1D (..)
  , mkBlendSpace1D
  , sampleBlendSpace1D
  , BlendSpace2D (..)
  , mkBlendSpace2D
  , sampleBlendSpace2D
  )
where

import Data.List (sortBy)
import Data.Ord (comparing)
import Ubx.Sim.Kits.Anim.Clip (AnimClip (..), remEuclidF, sampleClipAt)
import Ubx.Sim.Kits.Anim.Skeleton (AnimationPose, SkeletonAsset, lerpPose, restPose)

data CrossfadeState = CrossfadeState
  { cfsElapsedSec :: !Float
  , cfsDurationSec :: !Float
  , cfsActive :: !Bool
  }
  deriving stock (Eq, Show)

defaultCrossfadeState :: CrossfadeState
defaultCrossfadeState = CrossfadeState 0.0 0.0 False

startCrossfade :: Float -> CrossfadeState
startCrossfade dur = CrossfadeState 0.0 (max 1e-4 dur) True

stepCrossfade :: Float -> CrossfadeState -> CrossfadeState
stepCrossfade dt st
  | not st.cfsActive = st
  | otherwise =
      let next = st.cfsElapsedSec + max 0.0 dt
       in if next >= st.cfsDurationSec
            then st {cfsElapsedSec = st.cfsDurationSec, cfsActive = False}
            else st {cfsElapsedSec = next}

crossfadeWeight :: CrossfadeState -> Float
crossfadeWeight st
  | not st.cfsActive && st.cfsDurationSec > 0.0 = 1.0
  | st.cfsDurationSec <= 1e-6 = 1.0
  | otherwise =
      let t = max 0.0 (min 1.0 (st.cfsElapsedSec / st.cfsDurationSec))
       in t * t * (3.0 - 2.0 * t)

blendCrossfade :: CrossfadeState -> AnimationPose -> AnimationPose -> AnimationPose
blendCrossfade st fromPose toPose = lerpPose fromPose toPose (crossfadeWeight st)

newtype BlendSpace1D = BlendSpace1D
  { bs1Samples :: [(Float, AnimClip)]
  }
  deriving stock (Eq, Show)

mkBlendSpace1D :: [(Float, AnimClip)] -> BlendSpace1D
mkBlendSpace1D = BlendSpace1D . sortBy (comparing fst)

sampleBlendSpace1D :: SkeletonAsset -> BlendSpace1D -> Float -> Float -> AnimationPose
sampleBlendSpace1D skel (BlendSpace1D samples) param normPhase =
  let phase = remEuclidF normPhase 1.0
   in case samples of
        [] -> restPose skel
        [(_, c)] -> sampleClipAt skel c (phase * c.acDurationSec)
        ((p0, c0) : rest)
          | param <= p0 -> sampleClipAt skel c0 (phase * c0.acDurationSec)
          | otherwise -> go phase (p0, c0) rest
 where
  go phase (_, prevC) [] = sampleClipAt skel prevC (phase * prevC.acDurationSec)
  go phase (p0, c0) ((p1, c1) : more)
    | param <= p1 =
        let alpha = max 0.0 (min 1.0 ((param - p0) / max 1e-6 (p1 - p0)))
            a = sampleClipAt skel c0 (phase * c0.acDurationSec)
            b = sampleClipAt skel c1 (phase * c1.acDurationSec)
         in lerpPose a b alpha
    | otherwise = go phase (p1, c1) more

newtype BlendSpace2D = BlendSpace2D
  { bs2Samples :: [((Float, Float), AnimClip)]
  }
  deriving stock (Eq, Show)

mkBlendSpace2D :: [((Float, Float), AnimClip)] -> BlendSpace2D
mkBlendSpace2D = BlendSpace2D

sampleBlendSpace2D :: SkeletonAsset -> BlendSpace2D -> (Float, Float) -> Float -> AnimationPose
sampleBlendSpace2D skel (BlendSpace2D samples) (px, py) normPhase
  | null samples = restPose skel
  | otherwise =
      let phase = remEuclidF normPhase 1.0
          scored =
            [ let dx = px - sx
                  dy = py - sy
                  d2 = dx * dx + dy * dy
               in (d2, clip)
            | ((sx, sy), clip) <- samples
            ]
       in case [c | (d2, c) <- scored, d2 <= 1e-8] of
            (exact : _) -> sampleClipAt skel exact (phase * exact.acDurationSec)
            [] ->
              let weighted = [(1.0 / (d2 + 1e-3), c) | (d2, c) <- scored]
                  sumW = foldl' (\acc (w, _) -> acc + w) 0.0 weighted
               in if sumW <= 1e-6
                    then restPose skel
                    else case weighted of
                      [] -> restPose skel
                      ((w0, c0) : rest) ->
                        let initPose = sampleClipAt skel c0 (phase * c0.acDurationSec)
                            initW = w0 / sumW
                            step (accPose, accW) (w, c) =
                              let wn = w / sumW
                                  accW' = accW + wn
                                  t = max 0.0 (min 1.0 (wn / max 1e-6 accW'))
                                  p = sampleClipAt skel c (phase * c.acDurationSec)
                               in (lerpPose accPose p t, accW')
                         in fst (foldl' step (initPose, initW) rest)
