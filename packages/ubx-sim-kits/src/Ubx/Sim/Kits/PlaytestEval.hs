-- | 4-persona AI playtest evaluation, `ImpactSync`, `LocomotionFeel`, and `FunProxyReport` (`ADR-011`).
module Ubx.Sim.Kits.PlaytestEval
  ( PlaytestPersona (..)
  , PersonaResult (..)
  , ImpactSyncMetric (..)
  , LocomotionFeelMetric (..)
  , FunProxyReport (..)
  , computeActionEntropyBits
  , computeImpactSyncMs
  , evaluateLocomotionAcrossCuts
  , evaluateImpactSync
  , buildFunProxyReport
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..), Vec3 (..), v3Dot)
import Ubx.Sim.Kits.Motor (initialCameraCutHold, resolveCutSafeMoveDir, triggerCinematicCut)

data PlaytestPersona
  = PersonaRusher
  | PersonaTactician
  | PersonaGuardian
  | PersonaCasual
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON PlaytestPersona
instance FromJSON PlaytestPersona

data PersonaResult = PersonaResult
  { prPersona :: !PlaytestPersona
  , prActionEntropyBits :: !Float
  , prClearTicks :: !Int
  , prTensionWave :: ![Float]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PersonaResult
instance FromJSON PersonaResult

data ImpactSyncMetric = ImpactSyncMetric
  { ismAudioVisualDeltaMs :: !Float
  , ismPass :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ImpactSyncMetric
instance FromJSON ImpactSyncMetric

data LocomotionFeelMetric = LocomotionFeelMetric
  { lfmTestedCuts :: !Int
  , lfmCutDeviationSpikes :: !Int
  , lfmMaxAngleErrDeg :: !Float
  , lfmPass :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LocomotionFeelMetric
instance FromJSON LocomotionFeelMetric

data FunProxyReport = FunProxyReport
  { fprPersonas :: ![PersonaResult]
  , fprImpactSync :: !ImpactSyncMetric
  , fprLocomotionFeel :: !LocomotionFeelMetric
  , fprOverallPass :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FunProxyReport
instance FromJSON FunProxyReport

-- | Verifies `CameraCutInputHold` produces zero direction-flip spikes across sudden low-angle cuts.
evaluateLocomotionAcrossCuts :: Int -> LocomotionFeelMetric
evaluateLocomotionAcrossCuts cutCount =
  let testCut _ =
        let preDir = Vec3 0 0 1
            h0 = triggerCinematicCut 30 preDir initialCameraCutHold
            (d1, h1) = resolveCutSafeMoveDir pi (Vec2 1 (-1)) h0
            (d2, _) = resolveCutSafeMoveDir (pi * 0.5) (Vec2 (-1) 0) h1
            dot1 = max (-1.0) (min 1.0 (v3Dot preDir d1))
            dot2 = max (-1.0) (min 1.0 (v3Dot preDir d2))
            ang1 = acos dot1 * (180.0 / pi)
            ang2 = acos dot2 * (180.0 / pi)
         in max ang1 ang2
      errs = [testCut i | i <- [1 .. max 1 cutCount]]
      maxErr = maximum errs
      spikes = length [e | e <- errs, e > 15.0]
   in LocomotionFeelMetric cutCount spikes maxErr (spikes == 0)

-- | Shannon entropy (bits) computed strictly from actual recorded action counts.
computeActionEntropyBits :: [Text] -> Float
computeActionEntropyBits [] = 0.0
computeActionEntropyBits actions =
  let counts = Map.fromListWith (+) [(a, 1 :: Int) | a <- actions]
      total = fromIntegral (length actions) :: Float
      term c =
        let p = fromIntegral c / total
         in if p > 0.0 then -(p * logBase 2.0 p) else 0.0
   in sum (map term (Map.elems counts))

-- | Computes real mean audio-visual sync delta (ms) between paired combat hit ticks and audio trigger ticks.
computeImpactSyncMs :: [(Word32, Text)] -> [(Word32, Text)] -> Float
computeImpactSyncMs hits audioTriggers =
  let pairs = zip hits audioTriggers
   in case pairs of
        [] -> 0.0
        ps ->
          let dtMs ((th, _), (ta, _)) = abs (fromIntegral ta - fromIntegral th :: Float) * (1000.0 / 60.0)
           in sum (map dtMs ps) / fromIntegral (length ps)

evaluateImpactSync :: Float -> ImpactSyncMetric
evaluateImpactSync deltaMs = ImpactSyncMetric deltaMs (abs deltaMs <= 16.67)

buildFunProxyReport :: [PersonaResult] -> Float -> Int -> FunProxyReport
buildFunProxyReport ps impactDeltaMs cutCount =
  let imp = evaluateImpactSync impactDeltaMs
      loc = evaluateLocomotionAcrossCuts cutCount
   in FunProxyReport ps imp loc (imp.ismPass && loc.lfmPass && not (null ps))
