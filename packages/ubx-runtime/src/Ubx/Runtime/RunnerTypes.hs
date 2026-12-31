-- | Generic runtime application lifecycle hook interface (`Phase 10-C`).
module Ubx.Runtime.RunnerTypes
  ( RuntimeLoopConfig (..)
  , defaultRuntimeLoopConfig
  , RuntimeRunSummary (..)
  , RuntimeAppHooks (..)
  )
where

import Data.Text (Text)
import Data.Word (Word64)
import Ubx.Core.Schema (VirtualAssetIo)
import Ubx.Runtime.InputDevices (RuntimeInputEvent)

data RuntimeLoopConfig = RuntimeLoopConfig
  { rlcFixedDtSec :: !Float
  , rlcMaxFrames :: !Int
  , rlcMaxTicks :: !Int
  , rlcTicksPerFrame :: !Int
  }
  deriving stock (Eq, Show)

defaultRuntimeLoopConfig :: RuntimeLoopConfig
defaultRuntimeLoopConfig = RuntimeLoopConfig (1.0 / 60.0) 60 600 1

data RuntimeRunSummary = RuntimeRunSummary
  { rrsFramesRendered :: !Int
  , rrsTicksSimulated :: !Word64
  , rrsHotReloads :: !Int
  }
  deriving stock (Eq, Show)

data RuntimeAppHooks state frame = RuntimeAppHooks
  { rahOnInit :: VirtualAssetIo -> IO state
  , rahOnInput :: RuntimeInputEvent -> state -> IO state
  , rahOnHotReload :: Word64 -> Maybe Text -> state -> IO state
  , rahOnFixedTick :: Word64 -> Float -> state -> IO state
  , rahOnPreRender :: state -> IO state
  , rahExtractFrame :: state -> IO frame
  , rahOnFrameRendered :: Word64 -> frame -> state -> IO state
  , rahOnShutdown :: state -> IO ()
  }
