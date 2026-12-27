-- | Playtest watchdog deriving fps/max/p99 strictly from measured frame durations (`Phase 5` / `7-A`).
module Ubx.Runtime.Watchdog
  ( WatchdogThresholds (..)
  , WatchdogSample (..)
  , WatchdogVerdict (..)
  , defaultWatchdogThresholds
  , sampleFromFrameTimes
  , evaluateWatchdog
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (sort)
import Data.Text (Text)
import GHC.Generics (Generic)

data WatchdogThresholds = WatchdogThresholds
  { wtMaxFloorFalls :: !Int
  , wtMaxTransferStallMs :: !Double
  , wtMaxBackpressureViolations :: !Int
  , wtMaxFrameMs :: !Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON WatchdogThresholds
instance FromJSON WatchdogThresholds

data WatchdogSample = WatchdogSample
  { wsFloorFalls :: !Int
  , wsTransferStallMs :: !Double
  , wsRamBackpressureViolations :: !Int
  , wsMaxFrameMs :: !Double
  , wsP99FrameMs :: !Double
  , wsAvgFps :: !Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON WatchdogSample
instance FromJSON WatchdogSample

data WatchdogVerdict = WatchdogVerdict
  { wvOk :: !Bool
  , wvViolations :: ![Text]
  , wvSample :: !WatchdogSample
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON WatchdogVerdict

defaultWatchdogThresholds :: WatchdogThresholds
defaultWatchdogThresholds =
  WatchdogThresholds
    { wtMaxFloorFalls = 0
    , wtMaxTransferStallMs = 0.0
    , wtMaxBackpressureViolations = 0
    , wtMaxFrameMs = 33.34
    }

-- | Builds a `WatchdogSample` strictly from measured per-frame durations in milliseconds.
sampleFromFrameTimes :: Int -> Double -> Int -> [Double] -> WatchdogSample
sampleFromFrameTimes floorFalls stallMs bpViol frameTimesMs =
  case sort frameTimesMs of
    [] -> WatchdogSample floorFalls stallMs bpViol 0.0 0.0 0.0
    sorted ->
      let n = length sorted
          avgMs = sum sorted / fromIntegral n
          maxMs = last sorted
          p99Idx = min (n - 1) (floor (fromIntegral (n - 1) * (0.99 :: Double)))
          p99Ms = sorted !! p99Idx
          fps = if avgMs > 0.0 then 1000.0 / avgMs else 0.0
       in WatchdogSample floorFalls stallMs bpViol maxMs p99Ms fps

evaluateWatchdog :: WatchdogThresholds -> WatchdogSample -> WatchdogVerdict
evaluateWatchdog th s =
  let vs =
        ["floor_falls > max" | s.wsFloorFalls > th.wtMaxFloorFalls]
          <> ["transfer_stall_ms > max" | s.wsTransferStallMs > th.wtMaxTransferStallMs]
          <> [ "ram_backpressure_violations > max"
             | s.wsRamBackpressureViolations > th.wtMaxBackpressureViolations
             ]
          <> ["max_frame_ms > max" | s.wsMaxFrameMs > th.wtMaxFrameMs]
   in WatchdogVerdict (null vs) vs s
