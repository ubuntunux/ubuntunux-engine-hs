-- | STM 2-Frame Render Ring & transfer queue stall/backpressure telemetry (`Phase 5`).
module Ubx.Runtime.RenderRing
  ( RingSlot (..)
  , RenderRingStats (..)
  , TwoFrameRenderRing
  , newTwoFrameRenderRing
  , submitFrameToRing
  , consumeFrameFromRing
  , readRingStats
  )
where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , readTVarIO
  , writeTVar
  )
import Data.Word (Word64)
import GHC.Generics (Generic)

data RingSlot a = RingSlot
  { rsFrameIndex :: !Word64
  , rsPayloadBytes :: !Int
  , rsPayload :: !a
  }
  deriving stock (Eq, Show, Generic)

data RenderRingStats = RenderRingStats
  { rrsSubmittedFrames :: !Word64
  , rrsConsumedFrames :: !Word64
  , rrsTransferStallMs :: !Double
  , rrsRamBackpressureViolations :: !Int
  , rrsPeakBufferedBytes :: !Int
  }
  deriving stock (Eq, Show, Generic)

data TwoFrameRenderRing a = TwoFrameRenderRing
  { trrSlots :: !(TVar [RingSlot a])
  , trrMaxBytes :: !Int
  , trrStats :: !(TVar RenderRingStats)
  }

newTwoFrameRenderRing :: Int -> IO (TwoFrameRenderRing a)
newTwoFrameRenderRing maxBytes = do
  slots <- newTVarIO []
  stats <- newTVarIO (RenderRingStats 0 0 0.0 0 0)
  pure (TwoFrameRenderRing slots maxBytes stats)

-- | Non-blocking submit into the 2-frame ring; drops oldest only on backpressure violation.
submitFrameToRing :: TwoFrameRenderRing a -> RingSlot a -> IO Bool
submitFrameToRing ring slot = atomically $ do
  cur <- readTVar ring.trrSlots
  let buffered = sum (map (.rsPayloadBytes) cur) + slot.rsPayloadBytes
      overCap = length cur >= 2 || buffered > ring.trrMaxBytes
      nextSlots = if overCap then drop 1 cur <> [slot] else cur <> [slot]
      nextBytes = sum (map (.rsPayloadBytes) nextSlots)
  writeTVar ring.trrSlots nextSlots
  modifyTVar' ring.trrStats $ \st ->
    st
      { rrsSubmittedFrames = st.rrsSubmittedFrames + 1
      , rrsRamBackpressureViolations = st.rrsRamBackpressureViolations + if overCap then 1 else 0
      , rrsPeakBufferedBytes = max st.rrsPeakBufferedBytes nextBytes
      }
  pure (not overCap)

consumeFrameFromRing :: TwoFrameRenderRing a -> IO (Maybe (RingSlot a))
consumeFrameFromRing ring = atomically $ do
  cur <- readTVar ring.trrSlots
  case cur of
    [] -> pure Nothing
    (x : xs) -> do
      writeTVar ring.trrSlots xs
      modifyTVar' ring.trrStats $ \st -> st {rrsConsumedFrames = st.rrsConsumedFrames + 1}
      pure (Just x)

readRingStats :: TwoFrameRenderRing a -> IO RenderRingStats
readRingStats ring = readTVarIO ring.trrStats
