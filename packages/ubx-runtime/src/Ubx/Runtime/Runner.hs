{-# LANGUAGE CPP #-}

-- | Headless & SDL2 event-mapping runner for `RuntimeAppHooks` (`Phase 10-C`).
#ifdef UBX_NATIVE_DEVICES
module Ubx.Runtime.Runner
  ( runRuntimeAppHeadless
  , filterOsInputEvents
  , sdlEventToRuntimeInputs
  )
where
#else
module Ubx.Runtime.Runner
  ( runRuntimeAppHeadless
  , filterOsInputEvents
  )
where
#endif

import Control.Monad (foldM)
import Data.Word (Word64)
import Ubx.Core.Schema (VirtualAssetIo)
import Ubx.Runtime.FourLane (HotReloadBridge, readReloadGeneration)
import Ubx.Runtime.InputDevices (RuntimeInputEvent)
import Ubx.Runtime.RunnerTypes
  ( RuntimeAppHooks (..)
  , RuntimeLoopConfig (..)
  , RuntimeRunSummary (..)
  )
import Ubx.Runtime.Shutdown (ShutdownController, isShutdownRequested)

#ifdef UBX_NATIVE_DEVICES
import Data.Text qualified as T
import SDL qualified
import Ubx.Runtime.InputDevices (MouseButtonKind (..), RuntimeInputEvent (..), RuntimeKey (..))
#endif

filterOsInputEvents :: Bool -> [RuntimeInputEvent] -> [RuntimeInputEvent]
filterOsInputEvents True _ = []
filterOsInputEvents False evs = evs

runRuntimeAppHeadless ::
  RuntimeLoopConfig ->
  VirtualAssetIo ->
  Maybe HotReloadBridge ->
  ShutdownController ->
  RuntimeAppHooks state frame ->
  (state -> Bool) ->
  (frame -> IO ()) ->
  IO (state, RuntimeRunSummary)
runRuntimeAppHeadless cfg vfs mBridge ctrl hooks shouldStop submitFrame = do
  st0 <- hooks.rahOnInit vfs
  let go !st !frameIdx !tick !lastGen !reloads = do
        (stopReq, _) <- isShutdownRequested ctrl
        if stopReq || frameIdx >= max 0 cfg.rlcMaxFrames || shouldStop st
          then pure (st, RuntimeRunSummary frameIdx tick reloads)
          else do
            (stReloaded, nextGen, nextReloads) <- case mBridge of
              Nothing -> pure (st, lastGen, reloads)
              Just br -> do
                (g, mPath, _) <- readReloadGeneration br
                if g > lastGen
                  then do
                    st' <- hooks.rahOnHotReload g mPath st
                    pure (st', g, reloads + 1)
                  else pure (st, lastGen, reloads)
            let remTicks = max 0 (cfg.rlcMaxTicks - fromIntegral tick)
                nTicks = min (max 0 cfg.rlcTicksPerFrame) remTicks
                stepTick (s, t) _ = do
                  s' <- hooks.rahOnFixedTick t cfg.rlcFixedDtSec s
                  pure (s', t + 1)
            (stTicked, tick') <- foldM stepTick (stReloaded, tick) [1 .. nTicks]
            stPre <- hooks.rahOnPreRender stTicked
            fr <- hooks.rahExtractFrame stPre
            submitFrame fr
            stPost <- hooks.rahOnFrameRendered (fromIntegral frameIdx :: Word64) fr stPre
            go stPost (frameIdx + 1) tick' nextGen nextReloads
  (stFinal, summary) <- go st0 0 0 0 0
  hooks.rahOnShutdown stFinal
  pure (stFinal, summary)

#ifdef UBX_NATIVE_DEVICES
sdlKeycodeToRuntimeKey :: SDL.Keycode -> Maybe RuntimeKey
sdlKeycodeToRuntimeKey kc = case kc of
  SDL.KeycodeW -> Just KeyW
  SDL.KeycodeA -> Just KeyA
  SDL.KeycodeS -> Just KeyS
  SDL.KeycodeD -> Just KeyD
  SDL.KeycodeJ -> Just KeyJ
  SDL.KeycodeK -> Just KeyK
  SDL.KeycodeL -> Just KeyL
  SDL.KeycodeU -> Just KeyU
  SDL.KeycodeE -> Just KeyE
  SDL.KeycodeQ -> Just KeyQ
  SDL.KeycodeR -> Just KeyR
  SDL.KeycodeF -> Just KeyF
  SDL.KeycodeZ -> Just KeyZ
  SDL.KeycodeX -> Just KeyX
  SDL.Keycode1 -> Just Key1
  SDL.Keycode2 -> Just Key2
  SDL.Keycode3 -> Just Key3
  SDL.KeycodeUp -> Just KeyUp
  SDL.KeycodeDown -> Just KeyDown
  SDL.KeycodeLeft -> Just KeyLeft
  SDL.KeycodeRight -> Just KeyRight
  SDL.KeycodeSpace -> Just KeySpace
  SDL.KeycodeLShift -> Just KeyShift
  SDL.KeycodeRShift -> Just KeyShift
  SDL.KeycodeLCtrl -> Just KeyCtrl
  SDL.KeycodeRCtrl -> Just KeyCtrl
  SDL.KeycodeTab -> Just KeyTab
  SDL.KeycodeM -> Just KeyM
  SDL.KeycodeEscape -> Just KeyEscape
  SDL.KeycodeReturn -> Just KeyEnter
  SDL.KeycodeKPEnter -> Just KeyEnter
  SDL.KeycodeBackspace -> Just KeyBackspace
  SDL.KeycodeBackquote -> Just KeyBackquote
  SDL.KeycodeF1 -> Just KeyF1
  SDL.KeycodeF2 -> Just KeyF2
  SDL.KeycodeF3 -> Just KeyF3
  SDL.KeycodeF5 -> Just KeyF5
  SDL.KeycodeF9 -> Just KeyF9
  SDL.KeycodeF12 -> Just KeyF12
  _ -> Nothing

sdlEventToRuntimeInputs :: SDL.Event -> [RuntimeInputEvent]
sdlEventToRuntimeInputs ev = case SDL.eventPayload ev of
  SDL.KeyboardEvent kd ->
    let isPressed = SDL.keyboardEventKeyMotion kd == SDL.Pressed
     in case sdlKeycodeToRuntimeKey (SDL.keysymKeycode (SDL.keyboardEventKeysym kd)) of
          Just rk -> [EvKey rk isPressed]
          Nothing -> []
  SDL.TextInputEvent tid ->
    map EvTextChar (T.unpack (SDL.textInputEventText tid))
  SDL.MouseMotionEvent mme ->
    let SDL.P (SDL.V2 px py) = SDL.mouseMotionEventPos mme
        SDL.V2 rx ry = SDL.mouseMotionEventRelMotion mme
     in [ EvMouseMove (fromIntegral px) (fromIntegral py)
        , EvMouseDelta (fromIntegral rx) (fromIntegral ry)
        ]
  SDL.MouseButtonEvent mbe ->
    let isPressed = SDL.mouseButtonEventMotion mbe == SDL.Pressed
        mBtn = case SDL.mouseButtonEventButton mbe of
          SDL.ButtonLeft -> Just MouseLeft
          SDL.ButtonRight -> Just MouseRight
          SDL.ButtonMiddle -> Just MouseMiddle
          _ -> Nothing
     in case mBtn of
          Just b -> [EvMouseButton b isPressed]
          Nothing -> []
  SDL.WindowGainedKeyboardFocusEvent _ -> [EvFocusChanged True]
  SDL.WindowLostKeyboardFocusEvent _ -> [EvFocusChanged False]
  _ -> []
#endif
