-- | Lock-free `PipelinedTwoFrameRing` multithreaded runner (`Phase 9-C`).
-- Decouples `Sim Thread` (tick N+1) from a bound OS `Render Thread` (packet N)
-- via a bounded 2-slot `TBQueue` with deadlock timeout protection and zero shared `MVar`.
module Ubx.Runtime.PipelinedRunner
  ( ExecutionThreadingMode (..)
  , PipelinedRingReport (..)
  , runPipelinedTwoFrameRing
  )
where

import Control.Concurrent (forkIO, forkOS, newEmptyMVar, putMVar, rtsSupportsBoundThreads, takeMVar)
import Control.Concurrent.STM
  ( TBQueue
  , atomically
  , newTBQueueIO
  , orElse
  , readTBQueue
  , readTVar
  , registerDelay
  , retry
  , writeTBQueue
  )
import Control.Exception (SomeException, finally, try)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)

data ExecutionThreadingMode
  = ThreadingSingleThread
  | ThreadingPipelinedTwoFrameRing
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ExecutionThreadingMode
instance FromJSON ExecutionThreadingMode

data PipelinedRingReport = PipelinedRingReport
  { prrFramesRendered :: !Word64
  , prrTicksSimulated :: !Word64
  , prrPacketsSubmitted :: !Word64
  , prrPacketsDropped :: !Word64
  , prrDeadlocks :: !Word32
  , prrTotalGpuMs :: !Double
  , prrAvgGpuMs :: !Double
  , prrVvlErrors :: !Int
  , prrVvlWarnings :: !Int
  , prrDeviceName :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PipelinedRingReport

writeWithTimeout :: TBQueue a -> Int -> a -> IO Bool
writeWithTimeout q timeoutUs item = do
  expired <- registerDelay timeoutUs
  atomically $
    (writeTBQueue q item >> pure True)
      `orElse` ( do
                   isExp <- readTVar expired
                   if isExp then pure False else retry
               )

readWithTimeout :: TBQueue a -> Int -> IO (Maybe a)
readWithTimeout q timeoutUs = do
  expired <- registerDelay timeoutUs
  atomically $
    (Just <$> readTBQueue q)
      `orElse` ( do
                   isExp <- readTVar expired
                   if isExp then pure Nothing else retry
               )

runPipelinedTwoFrameRing ::
  Word64 ->
  Int ->
  IO (Either Text r) ->
  (r -> p -> IO (Either Text Double)) ->
  (r -> IO (Int, Int, Text)) ->
  (r -> IO ()) ->
  (Word64 -> IO p) ->
  IO (Either Text PipelinedRingReport)
runPipelinedTwoFrameRing totalFrames timeoutUs initRenderer renderPacket readTelemetry shutdownRenderer producePacket = do
  q <- newTBQueueIO 2
  doneVar <- newEmptyMVar
  let spawnRender = if rtsSupportsBoundThreads then forkOS else forkIO
  _ <- spawnRender $ do
    eRend <- initRenderer
    res <- case eRend of
      Left err -> pure (Left err)
      Right r ->
        ( do
            let loop !rendered !gpuSum !deadlocks = do
                  mMsg <- readWithTimeout q timeoutUs
                  case mMsg of
                    Nothing -> pure (Right (rendered, gpuSum, deadlocks + 1))
                    Just Nothing -> pure (Right (rendered, gpuSum, deadlocks))
                    Just (Just pkt) -> do
                      eMs <- renderPacket r pkt
                      case eMs of
                        Left err -> pure (Left err)
                        Right ms -> loop (rendered + 1) (gpuSum + ms) deadlocks
            loopRes <- loop (0 :: Word64) (0.0 :: Double) (0 :: Word32)
            (vErr, vWarn, devName) <- readTelemetry r
            pure $ case loopRes of
              Left err -> Left err
              Right (ren, gSum, dl) -> Right (ren, gSum, vErr, vWarn, dl, devName)
        )
          `finally` shutdownRenderer r
    putMVar doneVar res

  let simLoop !tick !submitted !dropped !simDeadlocks
        | tick >= totalFrames = pure (tick, submitted, dropped, simDeadlocks)
        | otherwise = do
            ePkt <- try @SomeException (producePacket tick)
            case ePkt of
              Left _ -> pure (tick, submitted, dropped + 1, simDeadlocks)
              Right pkt -> do
                ok <- writeWithTimeout q timeoutUs (Just pkt)
                if ok
                  then simLoop (tick + 1) (submitted + 1) dropped simDeadlocks
                  else pure (tick + 1, submitted, dropped, simDeadlocks + 1)

  (ticksSim, submitted, dropped, simDl) <- simLoop 0 0 0 0
  _ <- writeWithTimeout q timeoutUs Nothing
  renderOut <- takeMVar doneVar
  pure $ case renderOut of
    Left err -> Left (T.take 512 err)
    Right (ren, gSum, vErr, vWarn, renDl, devName) ->
      let avgMs = if ren > 0 then gSum / fromIntegral ren else 0.0
       in Right
            PipelinedRingReport
              { prrFramesRendered = ren
              , prrTicksSimulated = ticksSim
              , prrPacketsSubmitted = submitted
              , prrPacketsDropped = dropped
              , prrDeadlocks = simDl + renDl
              , prrTotalGpuMs = gSum
              , prrAvgGpuMs = avgMs
              , prrVvlErrors = vErr
              , prrVvlWarnings = vWarn
              , prrDeviceName = devName
              }
