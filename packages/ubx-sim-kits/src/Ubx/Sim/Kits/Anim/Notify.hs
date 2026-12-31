-- | Generic tag-based `AnimNotify` trigger & ranged event dispatcher (`Phase 8-B`).
module Ubx.Sim.Kits.Anim.Notify
  ( AnimNotifyKind (..)
  , AnimNotifyEvent (..)
  , collectAnimNotifies
  )
where

import Data.Text (Text)
import Ubx.Core.Schema (AnimEventMarker (..))

data AnimNotifyKind
  = NotifyTrigger
  | NotifyRangeEnter
  | NotifyRangeActive
  | NotifyRangeExit
  deriving stock (Eq, Ord, Show)

data AnimNotifyEvent = AnimNotifyEvent
  { aneName :: !Text
  , aneTag :: !Text
  , aneKind :: !AnimNotifyKind
  , aneNormalizedTime :: !Float
  }
  deriving stock (Eq, Show)

crossed :: Float -> Float -> Float -> Float -> Bool -> Bool
crossed t prev curr dur wrapped
  | wrapped = (t > prev && t <= dur) || (t >= 0.0 && t <= curr)
  | otherwise = t > prev && t <= curr

inside :: Float -> Float -> Float -> Bool
inside t start end = t >= start && t <= end

collectAnimNotifies :: [AnimEventMarker] -> Float -> Float -> Float -> Bool -> [AnimNotifyEvent]
collectAnimNotifies markers prevTimeSec currTimeSec durationSec wrapped =
  let dur = max 1e-6 durationSec
      norm = max 0.0 (min 1.0 (currTimeSec / dur))
      eval m
        | m.aemDurationSec <= 1e-5 =
            [ AnimNotifyEvent m.aemName m.aemTag NotifyTrigger norm
            | crossed m.aemTimeSec prevTimeSec currTimeSec dur wrapped
            ]
        | otherwise =
            let start = m.aemTimeSec
                end = min dur (m.aemTimeSec + m.aemDurationSec)
                wasIn = inside prevTimeSec start end
                isIn = inside currTimeSec start end
             in if not wasIn && isIn
                  then [AnimNotifyEvent m.aemName m.aemTag NotifyRangeEnter norm]
                  else
                    if wasIn && isIn
                      then [AnimNotifyEvent m.aemName m.aemTag NotifyRangeActive norm]
                      else
                        if wasIn && not isIn
                          then [AnimNotifyEvent m.aemName m.aemTag NotifyRangeExit norm]
                          else
                            [ AnimNotifyEvent m.aemName m.aemTag NotifyRangeEnter norm
                            | crossed start prevTimeSec currTimeSec dur wrapped
                            ]
   in concatMap eval markers
