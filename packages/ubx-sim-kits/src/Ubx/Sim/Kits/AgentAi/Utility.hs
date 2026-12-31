-- | 5-factor Utility AI rhythm selector & `PlayPatternTracker` habit learner (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.Utility
  ( UtilityFactors (..)
  , totalUtilityScore
  , ActionRhythmState (..)
  , defaultActionRhythm
  , selectRhythmAction
  , PlayPatternTracker (..)
  , emptyPlayPatternTracker
  , observePlayPattern
  , playPatternRatio
  , dominantPlayHabit
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.AgentAi.Synapse (AffectVector, NeuralMemoryGraph, actionNeuralMultiplier)

data UtilityFactors = UtilityFactors
  { ufCapability :: !Float
  , ufGrowth :: !Float
  , ufGoal :: !Float
  , ufMemory :: !Float
  , ufNeural :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UtilityFactors
instance FromJSON UtilityFactors
instance HasJsonSchema UtilityFactors

totalUtilityScore :: UtilityFactors -> Float
totalUtilityScore f =
  max 0.0 $
    max 0.0 f.ufCapability
      * max 0.0 f.ufGrowth
      * max 0.0 f.ufGoal
      * max 0.0 f.ufMemory
      * max 0.0 f.ufNeural

data ActionRhythmState = ActionRhythmState
  { arsActiveAction :: !(Maybe Text)
  , arsElapsedSec :: !Float
  , arsCommitmentPlateauSec :: !Float
  , arsInertiaBonus :: !Float
  , arsRestSanctuaryActive :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultActionRhythm :: ActionRhythmState
defaultActionRhythm = ActionRhythmState Nothing 0.0 0.5 0.15 False

selectRhythmAction ::
  [(Text, UtilityFactors)] ->
  AffectVector ->
  NeuralMemoryGraph ->
  Float ->
  ActionRhythmState ->
  (Maybe (Text, Float), ActionRhythmState)
selectRhythmAction candidates affects graph dt st0 =
  let elapsed = st0.arsElapsedSec + max 0.0 dt
      scoreOne (name, factors) =
        let mNeural = actionNeuralMultiplier affects name graph
            baseScore = totalUtilityScore (factors {ufNeural = mNeural})
            withInertia =
              if st0.arsActiveAction == Just name
                then
                  let s1 = baseScore + st0.arsInertiaBonus
                   in if elapsed < st0.arsCommitmentPlateauSec then s1 * 1.35 else s1
                else baseScore
         in (name, withInertia)
      filtered =
        if st0.arsRestSanctuaryActive
          then [c | c@(n, _) <- candidates, n == "rest"]
          else candidates
      scored = map scoreOne filtered
   in case sortOn (Down . snd) scored of
        [] -> (Nothing, st0 {arsElapsedSec = elapsed})
        (best@(chosen, _) : _) ->
          let st' =
                if st0.arsActiveAction /= Just chosen
                  then st0 {arsActiveAction = Just chosen, arsElapsedSec = 0.0}
                  else st0 {arsElapsedSec = elapsed}
           in (Just best, st')

data PlayPatternTracker = PlayPatternTracker
  { pptCounts :: !(Map Text Word32)
  , pptTotalObservations :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PlayPatternTracker
instance FromJSON PlayPatternTracker
instance HasJsonSchema PlayPatternTracker

emptyPlayPatternTracker :: PlayPatternTracker
emptyPlayPatternTracker = PlayPatternTracker Map.empty 0

observePlayPattern :: Text -> PlayPatternTracker -> PlayPatternTracker
observePlayPattern tag tr =
  PlayPatternTracker
    (Map.insertWith (+) tag 1 tr.pptCounts)
    (if tr.pptTotalObservations == maxBound then maxBound else tr.pptTotalObservations + 1)

playPatternRatio :: Text -> PlayPatternTracker -> Float
playPatternRatio tag tr
  | tr.pptTotalObservations == 0 = 0.0
  | otherwise =
      fromIntegral (Map.findWithDefault 0 tag tr.pptCounts) / fromIntegral tr.pptTotalObservations

dominantPlayHabit :: PlayPatternTracker -> Maybe (Text, Float)
dominantPlayHabit tr
  | tr.pptTotalObservations == 0 = Nothing
  | otherwise =
      case sortOn (\(k, v) -> (Down v, k)) (Map.toList tr.pptCounts) of
        ((k, v) : _) -> Just (k, fromIntegral v / fromIntegral tr.pptTotalObservations)
        [] -> Nothing
