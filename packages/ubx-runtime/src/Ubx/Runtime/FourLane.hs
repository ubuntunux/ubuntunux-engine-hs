-- | STM 4-Lane Asset Streaming Loader & atomic HotReloadBridge (`ADR-009`, `ADR-010`).
module Ubx.Runtime.FourLane
  ( LoadLane (..)
  , AssetSlotState (..)
  , LoadRequest (..)
  , HotReloadBridge (..)
  , newHotReloadBridge
  , bumpReloadGeneration
  , readReloadGeneration
  , FourLaneLoader (..)
  , newFourLaneLoader
  , submitLoadRequest
  , setFloorSafetyLock
  , isFloorSafetyLocked
  , processNextLoad
  , lookupSlotState
  )
where

import Control.Concurrent.STM
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word64)

data LoadLane
  = LaneImmediate
  | LaneHigh
  | LaneStreaming
  | LaneBackground
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data AssetSlotState
  = SlotPlaceholder
  | SlotReady !ByteString
  | SlotFailed !Text
  deriving stock (Eq, Show)

data LoadRequest = LoadRequest
  { lrPath :: !Text
  , lrLane :: !LoadLane
  , lrEpoch :: !Word64
  }
  deriving stock (Eq, Show)

data HotReloadBridge = HotReloadBridge
  { hrbGeneration :: !(TVar Word64)
  , hrbLastEventPath :: !(TVar (Maybe Text))
  , hrbLastLatencyMs :: !(TVar Double)
  }

newHotReloadBridge :: IO HotReloadBridge
newHotReloadBridge =
  HotReloadBridge
    <$> newTVarIO 0
    <*> newTVarIO Nothing
    <*> newTVarIO 0.0

bumpReloadGeneration :: HotReloadBridge -> Text -> Double -> IO Word64
bumpReloadGeneration br path latencyMs = atomically $ do
  g <- readTVar br.hrbGeneration
  let g' = g + 1
  writeTVar br.hrbGeneration g'
  writeTVar br.hrbLastEventPath (Just path)
  writeTVar br.hrbLastLatencyMs latencyMs
  pure g'

readReloadGeneration :: HotReloadBridge -> IO (Word64, Maybe Text, Double)
readReloadGeneration br = atomically $ do
  g <- readTVar br.hrbGeneration
  p <- readTVar br.hrbLastEventPath
  ms <- readTVar br.hrbLastLatencyMs
  pure (g, p, ms)

data FourLaneLoader = FourLaneLoader
  { fllImmediate :: !(TBQueue LoadRequest)
  , fllHigh :: !(TBQueue LoadRequest)
  , fllStreaming :: !(TBQueue LoadRequest)
  , fllBackground :: !(TBQueue LoadRequest)
  , fllSlots :: !(TVar (Map Text AssetSlotState))
  , fllEpoch :: !(TVar Word64)
  , fllFloorLocked :: !(TVar Bool)
  }

newFourLaneLoader :: IO FourLaneLoader
newFourLaneLoader =
  FourLaneLoader
    <$> newTBQueueIO 64
    <*> newTBQueueIO 128
    <*> newTBQueueIO 256
    <*> newTBQueueIO 512
    <*> newTVarIO Map.empty
    <*> newTVarIO 1
    <*> newTVarIO False

submitLoadRequest :: FourLaneLoader -> LoadLane -> Text -> IO Word64
submitLoadRequest loader lane path = atomically $ do
  ep <- readTVar loader.fllEpoch
  let req = LoadRequest path lane ep
  slots <- readTVar loader.fllSlots
  writeTVar loader.fllSlots (Map.insertWith (\_ old -> old) path SlotPlaceholder slots)
  case lane of
    LaneImmediate -> writeTBQueue loader.fllImmediate req
    LaneHigh -> writeTBQueue loader.fllHigh req
    LaneStreaming -> writeTBQueue loader.fllStreaming req
    LaneBackground -> writeTBQueue loader.fllBackground req
  pure ep

setFloorSafetyLock :: FourLaneLoader -> Bool -> IO ()
setFloorSafetyLock loader locked = atomically (writeTVar loader.fllFloorLocked locked)

isFloorSafetyLocked :: FourLaneLoader -> IO Bool
isFloorSafetyLocked loader = readTVarIO loader.fllFloorLocked

-- | Dequeues strictly by lane priority (Immediate > High > Streaming > Background)
-- and atomically promotes Placeholder -> Ready without partial states.
processNextLoad :: FourLaneLoader -> (Text -> IO (Either Text ByteString)) -> IO (Maybe Text)
processNextLoad loader fetchFn = do
  mReq <- atomically $ do
    m0 <- tryReadTBQueue loader.fllImmediate
    case m0 of
      Just r -> pure (Just r)
      Nothing -> do
        m1 <- tryReadTBQueue loader.fllHigh
        case m1 of
          Just r -> pure (Just r)
          Nothing -> do
            m2 <- tryReadTBQueue loader.fllStreaming
            case m2 of
              Just r -> pure (Just r)
              Nothing -> tryReadTBQueue loader.fllBackground
  case mReq of
    Nothing -> pure Nothing
    Just req -> do
      res <- fetchFn req.lrPath
      atomically $ do
        slots <- readTVar loader.fllSlots
        let nextState = either SlotFailed SlotReady res
        writeTVar loader.fllSlots (Map.insert req.lrPath nextState slots)
      pure (Just req.lrPath)

lookupSlotState :: FourLaneLoader -> Text -> IO (Maybe AssetSlotState)
lookupSlotState loader path = Map.lookup path <$> readTVarIO loader.fllSlots
