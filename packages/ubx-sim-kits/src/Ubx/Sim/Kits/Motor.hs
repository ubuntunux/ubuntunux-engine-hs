-- | Motor controller, coyote/buffer, spring-arm camera, and Tokusatsu
-- `CameraCutInputHold` (`Local` mecha-relative control + `0.4..0.6s Input Hold`
-- preventing direction-flip spikes during sudden low-angle cinematic cuts).
module Ubx.Sim.Kits.Motor
  ( MotorConfig (..)
  , MotorState (..)
  , stepMotor
  , CameraCutMode (..)
  , CameraCutInputHold (..)
  , initialCameraCutHold
  , triggerCinematicCut
  , resolveCutSafeMoveDir
  )
where

import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..), Vec3 (..), forwardXz, safeNormalize, v3Add, v3Scale)

data MotorConfig = MotorConfig
  { mcMaxSpeedMps :: !Float
  , mcCoyoteTicks :: !Int
  , mcJumpBufferTicks :: !Int
  }
  deriving stock (Eq, Show, Generic)

data MotorState = MotorState
  { msPos :: !Vec3
  , msYawRad :: !Float
  , msGrounded :: !Bool
  , msCoyoteLeft :: !Int
  , msJumpBufferLeft :: !Int
  }
  deriving stock (Eq, Show, Generic)

stepMotor :: MotorConfig -> Float -> Vec2 -> Bool -> MotorState -> MotorState
stepMotor cfg dt moveInput wantJump st =
  let coyote' = if st.msGrounded then cfg.mcCoyoteTicks else max 0 (st.msCoyoteLeft - 1)
      buf' = if wantJump then cfg.mcJumpBufferTicks else max 0 (st.msJumpBufferLeft - 1)
      didJump = buf' > 0 && coyote' > 0
      dir = safeNormalize (Vec3 moveInput.v2x 0 moveInput.v2y)
      pos' = v3Add st.msPos (v3Scale (cfg.mcMaxSpeedMps * dt) dir)
   in st
        { msPos = pos' {v3y = if didJump then st.msPos.v3y + 1.0 else st.msPos.v3y}
        , msGrounded = not didJump && st.msGrounded
        , msCoyoteLeft = if didJump then 0 else coyote'
        , msJumpBufferLeft = if didJump then 0 else buf'
        }

data CameraCutMode
  = CameraStandardThirdPerson
  | CameraLowAngleCinematic
  deriving stock (Eq, Ord, Show, Generic)

data CameraCutInputHold = CameraCutInputHold
  { cchMode :: !CameraCutMode
  , cchHoldTicksLeft :: !Int
  , cchCachedLocalDir :: !Vec3
  , cchDefaultHoldTicks :: !Int
  }
  deriving stock (Eq, Show, Generic)

initialCameraCutHold :: CameraCutInputHold
initialCameraCutHold = CameraCutInputHold CameraStandardThirdPerson 0 (Vec3 0 0 1) 30

-- | Triggers a low-angle cinematic cut, locking the cached movement vector for `holdTicks` (`24..36` = `0.4..0.6s`).
triggerCinematicCut :: Int -> Vec3 -> CameraCutInputHold -> CameraCutInputHold
triggerCinematicCut holdTicks lastWorldDir hold =
  let clamped = max 24 (min 36 holdTicks)
   in hold
        { cchMode = CameraLowAngleCinematic
        , cchHoldTicksLeft = clamped
        , cchCachedLocalDir = safeNormalize lastWorldDir
        }

-- | Resolves movement direction safely across sudden camera angle cuts using
-- Local mecha-relative basis + Input Hold direction caching.
resolveCutSafeMoveDir :: Float -> Vec2 -> CameraCutInputHold -> (Vec3, CameraCutInputHold)
resolveCutSafeMoveDir mechaYawRad rawStick hold
  | hold.cchHoldTicksLeft > 0 =
      ( hold.cchCachedLocalDir
      , hold {cchHoldTicksLeft = hold.cchHoldTicksLeft - 1}
      )
  | otherwise =
      let fwd = forwardXz mechaYawRad
          right = Vec3 fwd.v3z 0 (-(fwd.v3x))
          worldDir = safeNormalize (v3Add (v3Scale rawStick.v2y fwd) (v3Scale rawStick.v2x right))
       in ( worldDir
          , hold {cchMode = CameraStandardThirdPerson, cchCachedLocalDir = worldDir}
          )
