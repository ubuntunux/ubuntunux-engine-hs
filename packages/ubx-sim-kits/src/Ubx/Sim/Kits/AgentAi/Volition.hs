-- | Voluntary compliance/reluctance/refusal evaluator with explainable reasons (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.Volition
  ( VolitionReason (..)
  , VolitionOutcome (..)
  , isVolitionAccepted
  , VolitionEvaluation (..)
  , RecentRefusalState (..)
  , emptyRecentRefusal
  , tickRecentRefusal
  , recordRefusal
  , repeatCountFor
  , VolitionRequest (..)
  , evaluateVolition
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word8)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.AgentAi.Dna (AgentDna (..))
import Ubx.Sim.Kits.AgentAi.Synapse (AffectDrive (DriveBond), AffectVector, getAffect)

data VolitionReason
  = ReasonInDanger
  | ReasonFurious
  | ReasonUpsetOrDistant
  | ReasonHungry
  | ReasonExhaustedOrSleepy
  | ReasonProtectiveWorry
  | ReasonSatiated
  | ReasonAbsorbedInActivity
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON VolitionReason
instance FromJSON VolitionReason
instance HasJsonSchema VolitionReason

data VolitionOutcome
  = AcceptWarm
  | AcceptReluctant !VolitionReason
  | Refuse !VolitionReason
  deriving stock (Eq, Show, Generic)

instance ToJSON VolitionOutcome
instance FromJSON VolitionOutcome
instance HasJsonSchema VolitionOutcome

isVolitionAccepted :: VolitionOutcome -> Bool
isVolitionAccepted (Refuse _) = False
isVolitionAccepted _ = True

data VolitionEvaluation = VolitionEvaluation
  { veOutcome :: !VolitionOutcome
  , veCompliance :: !Float
  , veResistance :: !Float
  , veMargin :: !Float
  , veDominantReason :: !(Maybe VolitionReason)
  }
  deriving stock (Eq, Show, Generic)

data RecentRefusalState = RecentRefusalState
  { rrsOptionTag :: !Word8
  , rrsReason :: !(Maybe VolitionReason)
  , rrsRepeatCount :: !Word8
  , rrsRemainingSec :: !Float
  }
  deriving stock (Eq, Show, Generic)

emptyRecentRefusal :: RecentRefusalState
emptyRecentRefusal = RecentRefusalState 0 Nothing 0 0.0

tickRecentRefusal :: Float -> RecentRefusalState -> RecentRefusalState
tickRecentRefusal dt st
  | st.rrsRemainingSec <= 0.0 = st
  | otherwise =
      let rem' = max 0.0 (st.rrsRemainingSec - max 0.0 dt)
       in if rem' == 0.0 then emptyRecentRefusal else st {rrsRemainingSec = rem'}

recordRefusal :: Word8 -> VolitionReason -> RecentRefusalState -> RecentRefusalState
recordRefusal optTag reason st =
  let rep =
        if st.rrsRemainingSec > 0.0 && st.rrsOptionTag == optTag && isJust st.rrsReason
          then if st.rrsRepeatCount == maxBound then maxBound else st.rrsRepeatCount + 1
          else 1
   in RecentRefusalState optTag (Just reason) rep 45.0

repeatCountFor :: Word8 -> RecentRefusalState -> Word8
repeatCountFor optTag st =
  if st.rrsRemainingSec > 0.0 && st.rrsOptionTag == optTag then st.rrsRepeatCount else 0

data VolitionRequest = VolitionRequest
  { vrOptionTag :: !Word8
  , vrAffects :: !AffectVector
  , vrDna :: !AgentDna
  , vrBond :: !Float
  , vrTrust :: !Float
  , vrFatigue :: !Float
  , vrInDanger :: !Bool
  , vrUpset :: !Float
  }
  deriving stock (Eq, Show)

evaluateVolition ::
  VolitionRequest -> RecentRefusalState -> (VolitionEvaluation, RecentRefusalState)
evaluateVolition req recent =
  let compliance =
        req.vrBond * 0.45
          + req.vrTrust * 0.35
          + req.vrDna.adAttachment * 0.25
          + getAffect DriveBond req.vrAffects * 0.25
      repeats = fromIntegral (repeatCountFor req.vrOptionTag recent) :: Float
      baseRes = req.vrDna.adAutonomy * 0.35 + req.vrUpset * 0.5 + req.vrFatigue * 0.4 + repeats * 0.16
      (res, dom0)
        | req.vrInDanger = (baseRes + 0.75, Just ReasonInDanger)
        | req.vrUpset > 0.65 = (baseRes, Just ReasonUpsetOrDistant)
        | req.vrFatigue > 0.72 = (baseRes, Just ReasonExhaustedOrSleepy)
        | repeats >= 1.0 = (baseRes, Just ReasonAbsorbedInActivity)
        | otherwise = (baseRes, Nothing)
      margin = compliance - res
   in if margin >= 0.15 && not req.vrInDanger
        then (VolitionEvaluation AcceptWarm compliance res margin dom0, recent)
        else
          if margin >= -0.25 && not req.vrInDanger
            then
              let reason = fromMaybe ReasonAbsorbedInActivity dom0
               in (VolitionEvaluation (AcceptReluctant reason) compliance res margin (Just reason), recent)
            else
              let reason = fromMaybe ReasonUpsetOrDistant dom0
                  recent' = recordRefusal req.vrOptionTag reason recent
               in (VolitionEvaluation (Refuse reason) compliance res margin (Just reason), recent')
