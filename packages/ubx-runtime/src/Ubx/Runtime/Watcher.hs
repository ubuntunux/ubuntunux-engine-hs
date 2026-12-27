-- | `fsnotify`-based `AutoCookWatcher` bumping `HotReloadBridge` (`< 300ms` target).
module Ubx.Runtime.Watcher
  ( AutoCookWatcher (..)
  , startLayerWatcher
  , stopLayerWatcher
  )
where

import Control.Monad (forM_, unless)
import Data.Text qualified as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (doesDirectoryExist)
import System.FSNotify qualified as FSN
import Ubx.Runtime.FourLane (HotReloadBridge, bumpReloadGeneration)

data AutoCookWatcher = AutoCookWatcher
  { acwManager :: !FSN.WatchManager
  , acwStops :: ![FSN.StopListening]
  }

startLayerWatcher :: [FilePath] -> HotReloadBridge -> IO AutoCookWatcher
startLayerWatcher dirs bridge = do
  mgr <- FSN.startManager
  stopsRef <- mapM (watchOne mgr) dirs
  pure (AutoCookWatcher mgr (concat stopsRef))
 where
  watchOne mgr dir = do
    exists <- doesDirectoryExist dir
    if not exists
      then pure []
      else do
        s <- FSN.watchTree mgr dir (const True) $ \ev -> do
          t0 <- getCurrentTime
          let fp = FSN.eventPath ev
          t1 <- getCurrentTime
          let ms = realToFrac (diffUTCTime t1 t0) * 1000.0
          unless (null fp) $ do
            _ <- bumpReloadGeneration bridge (T.pack fp) ms
            pure ()
        pure [s]

stopLayerWatcher :: AutoCookWatcher -> IO ()
stopLayerWatcher w = do
  forM_ w.acwStops id
  FSN.stopManager w.acwManager
