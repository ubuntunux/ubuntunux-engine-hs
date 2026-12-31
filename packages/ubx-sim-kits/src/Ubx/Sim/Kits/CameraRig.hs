-- | Generic third-person `OrbitCameraRig`: orbit, soft/hard lock-on framing, deterministic
-- trauma shake, and `_camera_collision` SAH BVH sweep (`Phase 9-A`).
module Ubx.Sim.Kits.CameraRig
  ( OrbitCameraLockMode (..)
  , OrbitCameraRigConfig (..)
  , defaultOrbitCameraRigConfig
  , OrbitCameraRigOutput (..)
  , OrbitCameraRigState (..)
  , mkOrbitCameraRig
  , addCameraTrauma
  , setCameraLock
  , stepOrbitCameraRig
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (isJust)
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( SeededRng
  , Vec3 (..)
  , nextFloat01
  , normalizedDiffRadian
  , safeNormalize
  , v3Add
  , v3Length
  , v3Scale
  , v3Sub
  )
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.SpatialBvh (RayHit (..), SahBvh, layerCameraCollision, sahRaycast)

data OrbitCameraLockMode
  = CamFreeOrbit
  | CamSoftLock
  | CamHardLock
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON OrbitCameraLockMode
instance FromJSON OrbitCameraLockMode
instance HasJsonSchema OrbitCameraLockMode

data OrbitCameraRigConfig = OrbitCameraRigConfig
  { ocrcArmLength :: !Float
  , ocrcMinLength :: !Float
  , ocrcPitchMinRad :: !Float
  , ocrcPitchMaxRad :: !Float
  , ocrcOrbitSmoothHz :: !Float
  , ocrcLockBlendHz :: !Float
  , ocrcShakeDecayHz :: !Float
  , ocrcMaxShakeOffsetM :: !Float
  , ocrcMaxShakeRollRad :: !Float
  , ocrcCeilingYClamp :: !(Maybe Float)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON OrbitCameraRigConfig
instance FromJSON OrbitCameraRigConfig
instance HasJsonSchema OrbitCameraRigConfig

defaultOrbitCameraRigConfig :: OrbitCameraRigConfig
defaultOrbitCameraRigConfig =
  OrbitCameraRigConfig
    { ocrcArmLength = 6.0
    , ocrcMinLength = 1.0
    , ocrcPitchMinRad = -0.65
    , ocrcPitchMaxRad = 0.95
    , ocrcOrbitSmoothHz = 12.0
    , ocrcLockBlendHz = 10.0
    , ocrcShakeDecayHz = 2.2
    , ocrcMaxShakeOffsetM = 0.35
    , ocrcMaxShakeRollRad = 0.06
    , ocrcCeilingYClamp = Nothing
    }

data OrbitCameraRigOutput = OrbitCameraRigOutput
  { ocroPosition :: !Vec3
  , ocroTarget :: !Vec3
  , ocroRollRad :: !Float
  , ocroCollisionClamped :: !Bool
  }
  deriving stock (Eq, Show)

data OrbitCameraRigState = OrbitCameraRigState
  { ocrsYawRad :: !Float
  , ocrsPitchRad :: !Float
  , ocrsTrauma :: !Float
  , ocrsLockMode :: !OrbitCameraLockMode
  , ocrsLockTarget :: !(Maybe Vec3)
  , ocrsConfig :: !OrbitCameraRigConfig
  }
  deriving stock (Eq, Show)

mkOrbitCameraRig :: OrbitCameraRigConfig -> OrbitCameraRigState
mkOrbitCameraRig = OrbitCameraRigState 0.0 0.25 0.0 CamFreeOrbit Nothing

addCameraTrauma :: Float -> OrbitCameraRigState -> OrbitCameraRigState
addCameraTrauma delta st =
  st {ocrsTrauma = max 0.0 (min 1.0 (st.ocrsTrauma + max 0.0 delta))}

setCameraLock :: OrbitCameraLockMode -> Maybe Vec3 -> OrbitCameraRigState -> OrbitCameraRigState
setCameraLock mode mTarget st =
  st
    { ocrsLockMode = if isJust mTarget then mode else CamFreeOrbit
    , ocrsLockTarget = mTarget
    }

stepOrbitCameraRig ::
  Vec3 ->
  (Float, Float) ->
  SahBvh ->
  SeededRng ->
  Float ->
  OrbitCameraRigState ->
  (OrbitCameraRigOutput, OrbitCameraRigState, SeededRng)
stepOrbitCameraRig pivot (dyaw, dpitch) bvh rng0 dt st0 =
  let cfg = st0.ocrsConfig
      clampPitch p = max cfg.ocrcPitchMinRad (min cfg.ocrcPitchMaxRad p)
      yaw1 = st0.ocrsYawRad + dyaw
      pitch1 = clampPitch (st0.ocrsPitchRad + dpitch)
      (yaw2, pitch2, lookTarget) = case st0.ocrsLockTarget of
        Nothing -> (yaw1, pitch1, pivot)
        Just tgt ->
          let toT@(Vec3 tx ty tz) = v3Sub tgt pivot
              horiz = sqrt (tx * tx + tz * tz)
           in if horiz <= 1e-4
                then (yaw1, pitch1, pivot)
                else
                  let tYaw = atan2 tx tz
                      tPitch = clampPitch (atan2 (-ty) horiz)
                      rate = case st0.ocrsLockMode of
                        CamHardLock -> max 0.0 (min 1.0 (1.0 - exp (-(cfg.ocrcLockBlendHz * dt))))
                        CamSoftLock -> max 0.0 (min 1.0 (1.0 - exp (-(cfg.ocrcLockBlendHz * 0.35 * dt))))
                        CamFreeOrbit -> 0.0
                      focusAlpha = if st0.ocrsLockMode == CamHardLock then 0.45 else 0.2
                   in ( yaw1 + normalizedDiffRadian yaw1 tYaw * rate
                      , pitch1 + (tPitch - pitch1) * rate
                      , v3Add pivot (v3Scale focusAlpha toT)
                      )
      sp = sin pitch2
      cp = cos pitch2
      sy = sin yaw2
      cy = cos yaw2
      backDir = safeNormalize (Vec3 (-(sy * cp)) sp (-(cy * cp)))
      hitDist = case sahRaycast pivot backDir cfg.ocrcArmLength layerCameraCollision bvh of
        Just hit -> max cfg.ocrcMinLength (hit.rhDistance - 0.15)
        Nothing -> cfg.ocrcArmLength
      rawPos@(Vec3 rx ry rz) = v3Add pivot (v3Scale hitDist backDir)
      clampedPos = case cfg.ocrcCeilingYClamp of
        Just ceilY -> Vec3 rx (min ceilY ry) rz
        Nothing -> rawPos
      colClamped = v3Length (v3Sub clampedPos pivot) + 0.05 < cfg.ocrcArmLength
      shakeAmp = st0.ocrsTrauma * st0.ocrsTrauma
      (finalPos, rollRad, rngF) =
        if shakeAmp <= 1e-5
          then (clampedPos, 0.0, rng0)
          else
            let (u1, rng1) = nextFloat01 rng0
                (u2, rng2) = nextFloat01 rng1
                (u3, rng3) = nextFloat01 rng2
                ox = (u1 * 2.0 - 1.0) * cfg.ocrcMaxShakeOffsetM * shakeAmp
                oy = (u2 * 2.0 - 1.0) * cfg.ocrcMaxShakeOffsetM * shakeAmp
                rr = (u3 * 2.0 - 1.0) * cfg.ocrcMaxShakeRollRad * shakeAmp
                Vec3 cpx cpy cpz = clampedPos
             in (Vec3 (cpx + ox) (cpy + oy) cpz, rr, rng3)
      trauma' = max 0.0 (st0.ocrsTrauma - cfg.ocrcShakeDecayHz * dt)
      out = OrbitCameraRigOutput finalPos lookTarget rollRad colClamped
      st' = st0 {ocrsYawRad = yaw2, ocrsPitchRad = pitch2, ocrsTrauma = trauma'}
   in (out, st', rngF)
