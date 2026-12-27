-- | Timeline scenario tracks and 3-player Co-op input slots (`ADR-008`).
module Ubx.Sim.Kits.ScenarioCoop
  ( CoopPlayerSlot (..)
  , CoopInputBundle (..)
  , TimelineTrackEvent (..)
  , activeTrackEvents
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..))

data CoopPlayerSlot = SlotPlayer1 | SlotPlayer2 | SlotPlayer3
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON CoopPlayerSlot
instance FromJSON CoopPlayerSlot

data CoopInputBundle = CoopInputBundle
  { cibTick :: !Word32
  , cibSlot :: !CoopPlayerSlot
  , cibMove :: !Vec2
  , cibAttack :: !Bool
  , cibCombineReady :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CoopInputBundle
instance FromJSON CoopInputBundle

data TimelineTrackEvent = TimelineTrackEvent
  { tteStartTick :: !Word32
  , tteEndTick :: !Word32
  , tteTrackName :: !Text
  , tteCueId :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TimelineTrackEvent
instance FromJSON TimelineTrackEvent

activeTrackEvents :: Word32 -> [TimelineTrackEvent] -> [TimelineTrackEvent]
activeTrackEvents tick evs = [e | e <- evs, tick >= e.tteStartTick && tick <= e.tteEndTick]
