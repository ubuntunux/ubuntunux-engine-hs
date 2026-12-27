{-# LANGUAGE CPP #-}

-- | 5-stage graceful engine lifecycle & shutdown controller (`SIGINT`/`SIGTERM`).
module Ubx.Runtime.Shutdown
  ( LifecyclePhase (..)
  , ShutdownController
  , newShutdownController
  , installSignalHandlers
  , setLifecyclePhase
  , readLifecyclePhase
  , requestShutdown
  , isShutdownRequested
  , runSummaryTransitions
  )
where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

#if !defined(mingw32_HOST_OS)
import System.Posix.Signals (Handler (..), installHandler, sigINT, sigTERM)
#endif

data LifecyclePhase
  = PhaseInitializing
  | PhaseRunning
  | PhaseDraining
  | PhaseShuttingDown
  | PhaseTerminated
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON LifecyclePhase
instance FromJSON LifecyclePhase

data ShutdownController = ShutdownController
  { scPhase :: !(TVar LifecyclePhase)
  , scRequested :: !(TVar Bool)
  , scReason :: !(TVar (Maybe Text))
  }

newShutdownController :: IO ShutdownController
newShutdownController =
  ShutdownController
    <$> newTVarIO PhaseInitializing
    <*> newTVarIO False
    <*> newTVarIO Nothing

installSignalHandlers :: ShutdownController -> IO ()
installSignalHandlers ctrl = do
#if !defined(mingw32_HOST_OS)
  let onSig reason = Catch (requestShutdown ctrl reason)
  _ <- installHandler sigINT (onSig "SIGINT") Nothing
  _ <- installHandler sigTERM (onSig "SIGTERM") Nothing
  pure ()
#else
  let _ = ctrl
  pure ()
#endif

setLifecyclePhase :: ShutdownController -> LifecyclePhase -> IO ()
setLifecyclePhase ctrl ph = atomically (writeTVar ctrl.scPhase ph)

readLifecyclePhase :: ShutdownController -> IO LifecyclePhase
readLifecyclePhase ctrl = readTVarIO ctrl.scPhase

requestShutdown :: ShutdownController -> Text -> IO ()
requestShutdown ctrl reason =
  atomically $ do
    writeTVar ctrl.scRequested True
    writeTVar ctrl.scReason (Just reason)

isShutdownRequested :: ShutdownController -> IO (Bool, Maybe Text)
isShutdownRequested ctrl = atomically $ (,) <$> readTVar ctrl.scRequested <*> readTVar ctrl.scReason

runSummaryTransitions :: [LifecyclePhase]
runSummaryTransitions =
  [PhaseInitializing, PhaseRunning, PhaseDraining, PhaseShuttingDown, PhaseTerminated]
