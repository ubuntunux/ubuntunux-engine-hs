-- | Persistent `NpcMind`, `StoryletDirector`, and expressive `SomaticExpressiveState` (`Phase 9-A`).
module Ubx.Sim.Kits.AgentAi.Mind
  ( OffMapSimState (..)
  , BodyHistoryState (..)
  , NpcMind (..)
  , StoryletTone (..)
  , StoryletBeat (..)
  , StoryletDirector (..)
  , emptyStoryletDirector
  , chooseNextStoryletTone
  , triggerStoryletBeat
  , BubbleKind (..)
  , SomaticExpressiveState (..)
  , defaultSomaticExpressive
  , updateGazeYaw
  , tryShowBubble
  , tickSomaticExpressive
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Set (Set)
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (degreeToRadian, normalizedDiffRadian)
import Ubx.Core.Schema (HasJsonSchema)

data OffMapSimState = OffMapSimState
  { omsHomeRegionId :: !Text
  , omsThreatLevel :: !Float
  , omsTurnsUnprotected :: !Word32
  , omsAlive :: !Bool
  , omsStatusTag :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON OffMapSimState
instance FromJSON OffMapSimState
instance HasJsonSchema OffMapSimState

data BodyHistoryState = BodyHistoryState
  { bhsScars :: ![Text]
  , bhsFatigueCarryover :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BodyHistoryState
instance FromJSON BodyHistoryState
instance HasJsonSchema BodyHistoryState

data NpcMind = NpcMind
  { nmActorId :: !Text
  , nmOffmap :: !OffMapSimState
  , nmBodyHistory :: !BodyHistoryState
  , nmActiveGoals :: ![Text]
  , nmInventory :: ![Text]
  , nmBond :: !Float
  , nmTrust :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NpcMind
instance FromJSON NpcMind
instance HasJsonSchema NpcMind

data StoryletTone
  = ToneEverydayWarmth
  | ToneFriction
  | ToneMilestone
  | ToneCrisis
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON StoryletTone
instance FromJSON StoryletTone
instance HasJsonSchema StoryletTone

data StoryletBeat = StoryletBeat
  { sbId :: !Text
  , sbTone :: !StoryletTone
  , sbIsAmbientHandoff :: !Bool
  , sbReleasedActorKeys :: !(Set Text)
  , sbControlModeLocked :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data StoryletDirector = StoryletDirector
  { sdActiveBeat :: !(Maybe StoryletBeat)
  , sdRecentTones :: ![StoryletTone]
  }
  deriving stock (Eq, Show, Generic)

emptyStoryletDirector :: StoryletDirector
emptyStoryletDirector = StoryletDirector Nothing []

chooseNextStoryletTone :: Float -> Bool -> StoryletDirector -> StoryletTone
chooseNextStoryletTone dangerRatio milestoneReady dir
  | milestoneReady = ToneMilestone
  | otherwise =
      let lastTwo = take 2 (reverse dir.sdRecentTones)
          consecCrisis = length lastTwo == 2 && all (== ToneCrisis) lastTwo
       in if dangerRatio >= 0.7 && not consecCrisis
            then ToneCrisis
            else if dangerRatio >= 0.4 then ToneFriction else ToneEverydayWarmth

triggerStoryletBeat :: StoryletBeat -> StoryletDirector -> StoryletDirector
triggerStoryletBeat beat dir =
  let appended = dir.sdRecentTones <> [beat.sbTone]
      trimmed = drop (max 0 (length appended - 16)) appended
   in StoryletDirector (Just beat) trimmed

data BubbleKind
  = BubbleNone
  | BubbleRequestQuestion
  | BubbleInviteExclaim
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON BubbleKind
instance FromJSON BubbleKind
instance HasJsonSchema BubbleKind

data SomaticExpressiveState = SomaticExpressiveState
  { sesGazeYawRad :: !Float
  , sesFaceExpression :: !Text
  , sesUpperBodyPose :: !Text
  , sesBubble :: !BubbleKind
  , sesBubbleCooldownSec :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultSomaticExpressive :: SomaticExpressiveState
defaultSomaticExpressive = SomaticExpressiveState 0.0 "neutral" "idle" BubbleNone 0.0

updateGazeYaw :: Float -> Float -> SomaticExpressiveState -> SomaticExpressiveState
updateGazeYaw targetYaw dt st =
  let maxStep = degreeToRadian 115.0 * max 0.0 dt
      diff = normalizedDiffRadian st.sesGazeYawRad targetYaw
      damped = if abs diff > pi * 0.5 then diff * 0.35 else diff
      step = max (-maxStep) (min maxStep damped)
   in st {sesGazeYawRad = st.sesGazeYawRad + step}

tryShowBubble :: BubbleKind -> Float -> SomaticExpressiveState -> (Bool, SomaticExpressiveState)
tryShowBubble kind cooldown st
  | st.sesBubbleCooldownSec > 0.0 || st.sesBubble == kind = (False, st)
  | otherwise = (True, st {sesBubble = kind, sesBubbleCooldownSec = max 0.5 cooldown})

tickSomaticExpressive :: Float -> SomaticExpressiveState -> SomaticExpressiveState
tickSomaticExpressive dt st =
  let nextCd = max 0.0 (st.sesBubbleCooldownSec - max 0.0 dt)
   in st
        { sesBubbleCooldownSec = nextCd
        , sesBubble = if nextCd == 0.0 then BubbleNone else st.sesBubble
        }
