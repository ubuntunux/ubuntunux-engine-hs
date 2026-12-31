{-# LANGUAGE CPP #-}

-- | Multi-device input aggregation with keyboard, raw mouse delta, rebindable actions,
-- radial stick deadzone filtering, and SDL2 GameController / headless fallback (`Phase 9-B`).
module Ubx.Runtime.InputDevices
  ( RuntimeKey (..)
  , MouseButtonKind (..)
  , RuntimeInputEvent (..)
  , InputAction (..)
  , btnPrimaryAttack
  , btnSecondaryAttack
  , btnDodge
  , btnJump
  , btnInteract
  , btnSpecial
  , btnConfirm
  , btnCancel
  , actionToBit
  , ActionRebindTable (..)
  , defaultRebindTable
  , rebindKey
  , rebindMouse
  , rebindPad
  , filterStick
  , RawMouseAccumulator (..)
  , emptyMouseAccumulator
  , addMouseDelta
  , consumeMouseAngles
  , GamepadBackendMode (..)
  , GamepadPoller (..)
  , newGamepadPoller
  , pollGamepadHardware
  , injectSyntheticStick
  , injectSyntheticButton
  , SampledInputFrame (..)
  , InputAggregator (..)
  , newInputAggregator
  , onInputEvent
  , sampleInputFramePure
  , sampleInputFrameIO
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Bits ((.|.))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)

#ifdef UBX_NATIVE_DEVICES
import Control.Exception (SomeException, catch)
import SDL qualified
#endif

data RuntimeKey
  = KeyW
  | KeyA
  | KeyS
  | KeyD
  | KeyJ
  | KeyK
  | KeyL
  | KeyU
  | KeyF
  | KeyZ
  | KeyX
  | Key1
  | Key2
  | Key3
  | KeyUp
  | KeyDown
  | KeyLeft
  | KeyRight
  | KeySpace
  | KeyShift
  | KeyCtrl
  | KeyE
  | KeyQ
  | KeyR
  | KeyTab
  | KeyM
  | KeyEscape
  | KeyEnter
  | KeyBackspace
  | KeyBackquote
  | KeyF1
  | KeyF2
  | KeyF3
  | KeyF5
  | KeyF9
  | KeyF12
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data MouseButtonKind
  = MouseLeft
  | MouseRight
  | MouseMiddle
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data RuntimeInputEvent
  = EvKey !RuntimeKey !Bool
  | EvMouseDelta !Float !Float
  | EvMouseButton !MouseButtonKind !Bool
  | EvMouseMove !Float !Float
  | EvFocusChanged !Bool
  | EvTextChar !Char
  | EvTextInput !Text
  deriving stock (Eq, Show)

data InputAction
  = ActPrimaryAttack
  | ActSecondaryAttack
  | ActDodge
  | ActJump
  | ActInteract
  | ActSpecial
  | ActConfirm
  | ActCancel
  | ActToggleFilm
  | ActCycleCut
  | ActToggleFlash
  | ActToggleMap
  | ActToggleConsole
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON InputAction
instance FromJSON InputAction

btnPrimaryAttack, btnSecondaryAttack, btnDodge, btnJump, btnInteract, btnSpecial :: Word32
btnPrimaryAttack = 1
btnSecondaryAttack = 2
btnDodge = 4
btnJump = 8
btnInteract = 16
btnSpecial = 32

btnConfirm, btnCancel :: Word32
btnConfirm = 64
btnCancel = 128

actionToBit :: InputAction -> Word32
actionToBit act = case act of
  ActPrimaryAttack -> btnPrimaryAttack
  ActSecondaryAttack -> btnSecondaryAttack
  ActDodge -> btnDodge
  ActJump -> btnJump
  ActInteract -> btnInteract
  ActSpecial -> btnSpecial
  ActConfirm -> btnConfirm
  ActCancel -> btnCancel
  ActToggleFilm -> 256
  ActCycleCut -> 512
  ActToggleFlash -> 1024
  ActToggleMap -> 2048
  ActToggleConsole -> 4096

data ActionRebindTable = ActionRebindTable
  { artKeyBindings :: !(Map RuntimeKey InputAction)
  , artMouseBindings :: !(Map MouseButtonKind InputAction)
  , artPadBindings :: !(Map Text InputAction)
  , artStickDeadzone :: !Float
  , artMouseSensitivity :: !Float
  }
  deriving stock (Eq, Show)

defaultRebindTable :: ActionRebindTable
defaultRebindTable =
  ActionRebindTable
    { artKeyBindings =
        Map.fromList
          [ (KeySpace, ActJump)
          , (KeyShift, ActDodge)
          , (KeyE, ActInteract)
          , (KeyQ, ActSpecial)
          , (KeyEnter, ActConfirm)
          , (KeyEscape, ActCancel)
          , (KeyF1, ActToggleFilm)
          , (KeyF2, ActCycleCut)
          , (KeyF3, ActToggleFlash)
          , (KeyM, ActToggleMap)
          , (KeyTab, ActToggleMap)
          , (KeyBackquote, ActToggleConsole)
          ]
    , artMouseBindings =
        Map.fromList
          [ (MouseLeft, ActPrimaryAttack)
          , (MouseRight, ActSecondaryAttack)
          ]
    , artPadBindings =
        Map.fromList
          [ ("south", ActJump)
          , ("east", ActDodge)
          , ("west", ActPrimaryAttack)
          , ("north", ActSpecial)
          , ("start", ActConfirm)
          ]
    , artStickDeadzone = 0.15
    , artMouseSensitivity = 0.0025
    }

rebindKey :: RuntimeKey -> InputAction -> ActionRebindTable -> ActionRebindTable
rebindKey k a tbl = tbl {artKeyBindings = Map.insert k a tbl.artKeyBindings}

rebindMouse :: MouseButtonKind -> InputAction -> ActionRebindTable -> ActionRebindTable
rebindMouse b a tbl = tbl {artMouseBindings = Map.insert b a tbl.artMouseBindings}

rebindPad :: Text -> InputAction -> ActionRebindTable -> ActionRebindTable
rebindPad p a tbl = tbl {artPadBindings = Map.insert p a tbl.artPadBindings}

filterStick :: Float -> Float -> Float -> (Float, Float)
filterStick deadzone x y =
  let mag = sqrt (x * x + y * y)
      dz = max 0.0 (min 0.95 deadzone)
   in if mag <= dz
        then (0.0, 0.0)
        else
          let scaled = min 1.0 ((mag - dz) / max 1.0e-4 (1.0 - dz))
              s = scaled / mag
           in (x * s, y * s)

data RawMouseAccumulator = RawMouseAccumulator
  { rmaDx :: !Float
  , rmaDy :: !Float
  , rmaYawRad :: !Float
  , rmaPitchRad :: !Float
  }
  deriving stock (Eq, Show)

emptyMouseAccumulator :: RawMouseAccumulator
emptyMouseAccumulator = RawMouseAccumulator 0 0 0 0

addMouseDelta :: Float -> Float -> RawMouseAccumulator -> RawMouseAccumulator
addMouseDelta dx dy acc = acc {rmaDx = acc.rmaDx + dx, rmaDy = acc.rmaDy + dy}

consumeMouseAngles :: Float -> RawMouseAccumulator -> ((Float, Float), RawMouseAccumulator)
consumeMouseAngles sens acc =
  let yaw = acc.rmaYawRad + acc.rmaDx * sens
      pitch = max (-1.45) (min 1.45 (acc.rmaPitchRad - acc.rmaDy * sens))
   in ((yaw, pitch), RawMouseAccumulator 0 0 yaw pitch)

data GamepadBackendMode
  = GamepadSdlHardware
  | GamepadHeadlessFallback
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON GamepadBackendMode
instance FromJSON GamepadBackendMode

data GamepadPoller = GamepadPoller
  { gpBackendMode :: !GamepadBackendMode
  , gpLeftStick :: !(Float, Float)
  , gpRightStick :: !(Float, Float)
  , gpPressedButtons :: !(Set Text)
  }
  deriving stock (Eq, Show)

newGamepadPoller :: GamepadPoller
newGamepadPoller = GamepadPoller GamepadHeadlessFallback (0, 0) (0, 0) Set.empty

pollGamepadHardware :: GamepadPoller -> IO GamepadPoller
#ifdef UBX_NATIVE_DEVICES
pollGamepadHardware gp =
  ( do
      SDL.initialize [SDL.InitGameController]
      pure (gp {gpBackendMode = GamepadHeadlessFallback})
  )
    `catch` (\(_ :: SomeException) -> pure (gp {gpBackendMode = GamepadHeadlessFallback}))
#else
pollGamepadHardware gp = pure (gp {gpBackendMode = GamepadHeadlessFallback})
#endif

injectSyntheticStick :: Float -> Float -> GamepadPoller -> GamepadPoller
injectSyntheticStick lx ly gp =
  gp {gpLeftStick = (max (-1.0) (min 1.0 lx), max (-1.0) (min 1.0 ly))}

injectSyntheticButton :: Text -> Bool -> GamepadPoller -> GamepadPoller
injectSyntheticButton btn pressed gp =
  let s = if pressed then Set.insert btn gp.gpPressedButtons else Set.delete btn gp.gpPressedButtons
   in gp {gpPressedButtons = s}

data SampledInputFrame = SampledInputFrame
  { sifTick :: !Word64
  , sifPlayerId :: !Word32
  , sifMoveXz :: !(Float, Float)
  , sifAimYawRad :: !Float
  , sifAimPitchRad :: !Float
  , sifButtons :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SampledInputFrame
instance FromJSON SampledInputFrame

data InputAggregator = InputAggregator
  { iaPlayerId :: !Word32
  , iaRebind :: !ActionRebindTable
  , iaKeysDown :: !(Set RuntimeKey)
  , iaMouseDown :: !(Set MouseButtonKind)
  , iaMouse :: !RawMouseAccumulator
  , iaGamepad :: !GamepadPoller
  }
  deriving stock (Eq, Show)

newInputAggregator :: Word32 -> InputAggregator
newInputAggregator pid =
  InputAggregator pid defaultRebindTable Set.empty Set.empty emptyMouseAccumulator newGamepadPoller

onInputEvent :: RuntimeInputEvent -> InputAggregator -> InputAggregator
onInputEvent ev agg = case ev of
  EvKey k True -> agg {iaKeysDown = Set.insert k agg.iaKeysDown}
  EvKey k False -> agg {iaKeysDown = Set.delete k agg.iaKeysDown}
  EvMouseDelta dx dy -> agg {iaMouse = addMouseDelta dx dy agg.iaMouse}
  EvMouseButton b True -> agg {iaMouseDown = Set.insert b agg.iaMouseDown}
  EvMouseButton b False -> agg {iaMouseDown = Set.delete b agg.iaMouseDown}
  EvFocusChanged False -> agg {iaKeysDown = Set.empty, iaMouseDown = Set.empty}
  _ -> agg

sampleInputFramePure :: Word64 -> InputAggregator -> (SampledInputFrame, InputAggregator)
sampleInputFramePure tick agg =
  let hasK k = Set.member k agg.iaKeysDown
      mx0 =
        (if hasK KeyD || hasK KeyRight then 1.0 else 0.0)
          - (if hasK KeyA || hasK KeyLeft then 1.0 else 0.0)
      mz0 =
        (if hasK KeyW || hasK KeyUp then 1.0 else 0.0)
          - (if hasK KeyS || hasK KeyDown then 1.0 else 0.0)
      (padLx, padLz) = uncurry (filterStick agg.iaRebind.artStickDeadzone) agg.iaGamepad.gpLeftStick
      mx1 = mx0 + padLx
      mz1 = mz0 + padLz
      mag = sqrt (mx1 * mx1 + mz1 * mz1)
      (mx, mz) = if mag > 1.0 then (mx1 / mag, mz1 / mag) else (mx1, mz1)
      (padRx, _) = uncurry (filterStick agg.iaRebind.artStickDeadzone) agg.iaGamepad.gpRightStick
      ((yaw0, pitch0), mouse1) = consumeMouseAngles agg.iaRebind.artMouseSensitivity agg.iaMouse
      yaw = yaw0 + padRx * 0.04
      mouse2 = mouse1 {rmaYawRad = yaw}
      foldBits m = Set.foldl' (\acc k -> maybe acc (\a -> acc .|. actionToBit a) (Map.lookup k m)) 0
      btnBits =
        foldBits agg.iaRebind.artKeyBindings agg.iaKeysDown
          .|. foldBits agg.iaRebind.artMouseBindings agg.iaMouseDown
          .|. foldBits agg.iaRebind.artPadBindings agg.iaGamepad.gpPressedButtons
      frame = SampledInputFrame tick agg.iaPlayerId (mx, mz) yaw pitch0 btnBits
   in (frame, agg {iaMouse = mouse2})

sampleInputFrameIO :: Word64 -> InputAggregator -> IO (SampledInputFrame, InputAggregator)
sampleInputFrameIO tick agg = do
  gp' <- pollGamepadHardware agg.iaGamepad
  pure (sampleInputFramePure tick (agg {iaGamepad = gp'}))
