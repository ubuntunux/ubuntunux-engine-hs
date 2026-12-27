-- | 1-tick world replay diff & exact bug-tick isolation (`ADR-011`).
module Ubx.Sim.Kits.ReplayDebug
  ( ReplayDiffReport (..)
  , isolateBugTick
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics (Generic)

data ReplayDiffReport = ReplayDiffReport
  { rdrExpectedTick :: !Word64
  , rdrDetectedTick :: !(Maybe Word64)
  , rdrBugIsolatedExactTick :: !Bool
  , rdrBaselineHash :: !Text
  , rdrDivergedHash :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReplayDiffReport
instance FromJSON ReplayDiffReport

-- | Compares baseline and perturbed BLAKE3 tick hash timelines to isolate the exact divergence tick.
isolateBugTick :: Word64 -> [(Word64, Text)] -> [(Word64, Text)] -> ReplayDiffReport
isolateBugTick expectedTick baseTimeline testTimeline =
  let pairDiff =
        [ (t, hBase, hTest)
        | ((t, hBase), (_, hTest)) <- zip baseTimeline testTimeline
        , hBase /= hTest
        ]
   in case pairDiff of
        ((t, hb, ht) : _) ->
          ReplayDiffReport expectedTick (Just t) (t == expectedTick) hb ht
        [] ->
          ReplayDiffReport expectedTick Nothing False "" ""
