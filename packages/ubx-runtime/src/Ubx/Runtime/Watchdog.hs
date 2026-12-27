-- | Playtest watchdog verifying zero floor falls, zero transfer stall, zero backpressure violations (`Phase 5`).
module Ubx.Runtime.Watchdog
  ( WatchdogThresholds (..)
  , WatchdogSample (..)
  , WatchdogVerdict (..)
  , defaultWatchdogThresholds
  , evaluateWatchdog
  )
where

import Data.Aeson (FromJSON, ToJSON)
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
