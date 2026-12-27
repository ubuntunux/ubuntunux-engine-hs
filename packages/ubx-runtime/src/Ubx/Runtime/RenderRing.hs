-- | STM 2-Frame Render Ring & real monotonic stall/backpressure telemetry (`Phase 5` / `7-A`).
module Ubx.Runtime.RenderRing
  ( RingSlot (..)
  , RenderRingStats (..)
  , TwoFrameRenderRing
  , StorableFrameRing (..)
  , newTwoFrameRenderRing
  , submitFrameToRing
  , consumeFrameFromRing
  , readRingStats
  , newStorableFrameRing
  , writeStorableRingSlot
  , readStorableRingSlot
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
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word64)
import Foreign.Storable (Storable)
import GHC.Clock (getMonotonicTimeNSec)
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

-- | Non-blocking submit into the 2-frame ring; drops oldest only on backpressure violation
-- and records real monotonic elapsed stall time whenever backpressure triggers.
submitFrameToRing :: TwoFrameRenderRing a -> RingSlot a -> IO Bool
submitFrameToRing ring slot = do
  t0 <- getMonotonicTimeNSec
  overCap <- atomically $ do
    cur <- readTVar ring.trrSlots
    let buffered = sum (map (.rsPayloadBytes) cur) + slot.rsPayloadBytes
        oc = length cur >= 2 || buffered > ring.trrMaxBytes
        nextSlots = if oc then drop 1 cur <> [slot] else cur <> [slot]
        nextBytes = sum (map (.rsPayloadBytes) nextSlots)
    writeTVar ring.trrSlots nextSlots
    modifyTVar' ring.trrStats $ \st ->
      st
        { rrsSubmittedFrames = st.rrsSubmittedFrames + 1
        , rrsRamBackpressureViolations = st.rrsRamBackpressureViolations + if oc then 1 else 0
        , rrsPeakBufferedBytes = max st.rrsPeakBufferedBytes nextBytes
        }
    pure oc
  t1 <- getMonotonicTimeNSec
  let elapsedMs = fromIntegral (t1 - t0) / 1.0e6 :: Double
  atomically $
    modifyTVar' ring.trrStats $ \st ->
      st {rrsTransferStallMs = st.rrsTransferStallMs + if overCap then elapsedMs else 0.0}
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

-- | Fixed-capacity 2-frame zero-allocation `Vector.Storable.Mutable` ring buffer
-- fulfilling the `ARCHITECTURE.md` render ring contract.
data StorableFrameRing a = StorableFrameRing
  { sfrSlots :: !(VSM.IOVector a, VSM.IOVector a)
  , sfrCapacity :: !Int
  , sfrWriteIdx :: !(TVar Word64)
  , sfrStallMs :: !(TVar Double)
  }

newStorableFrameRing :: Storable a => Int -> a -> IO (StorableFrameRing a)
newStorableFrameRing cap fill = do
  s0 <- VSM.replicate (max 1 cap) fill
  s1 <- VSM.replicate (max 1 cap) fill
  idxVar <- newTVarIO 0
  stallVar <- newTVarIO 0.0
  pure (StorableFrameRing (s0, s1) (max 1 cap) idxVar stallVar)

-- | Overwrites the inactive Storable slot in-place (zero heap buffer realloc per frame)
-- and returns the written slot parity (0 or 1).
writeStorableRingSlot :: Storable a => StorableFrameRing a -> VS.Vector a -> IO Int
writeStorableRingSlot ring payload = do
  t0 <- getMonotonicTimeNSec
  frameNum <- atomically $ do
    i <- readTVar ring.sfrWriteIdx
    writeTVar ring.sfrWriteIdx (i + 1)
    pure i
  let parity = fromIntegral (frameNum `mod` 2) :: Int
      target = if parity == 0 then fst ring.sfrSlots else snd ring.sfrSlots
      n = min ring.sfrCapacity (VS.length payload)
      go !k
        | k >= n = pure ()
        | otherwise = do
            VSM.write target k (payload VS.! k)
            go (k + 1)
  go 0
  t1 <- getMonotonicTimeNSec
  let dtMs = fromIntegral (t1 - t0) / 1.0e6 :: Double
  atomically (modifyTVar' ring.sfrStallMs (+ max 0.0 dtMs))
  pure parity

readStorableRingSlot :: Storable a => StorableFrameRing a -> Int -> IO (VS.Vector a)
readStorableRingSlot ring parity = do
  let src = if even parity then fst ring.sfrSlots else snd ring.sfrSlots
  VS.freeze src
