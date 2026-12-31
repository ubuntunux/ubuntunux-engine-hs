-- | Deterministic `KinematicCharacterMotor`: slope limit, stair step-up, wall slide,
-- actor capsule separation, coyote/buffered jump & damped external impulses (`Phase 8-C`).
module Ubx.Sim.Kits.MotorKinematic
  ( LocomotionMode (..)
  , KinematicMotorConfig (..)
  , defaultKinematicMotorConfig
  , KinematicMotorInput (..)
  , emptyKinematicMotorInput
  , KinematicMotorStepReport (..)
  , KinematicCharacterMotor (..)
  , mkKinematicMotor
  , applyMotorImpulse
  , stepKinematicMotor
  , stepKinematicMotorCutSafe
  , separateActorCapsules
  )
where

import Data.Maybe (fromMaybe)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math
  ( Aabb (..)
  , Vec2
  , Vec3 (..)
  , degreeToRadian
  , v3Add
  , v3LengthSq
  , v3Scale
  , v3Zero
  )
import Ubx.Core.Schema (HeightField, sampleHeightBilinear)
import Ubx.Sim.Kits.Motor (CameraCutInputHold, resolveCutSafeMoveDir)
import Ubx.Sim.Kits.Spatial (sampleHeightFieldNormal)
import Ubx.Sim.Kits.SpatialBvh (CollisionVolume (..), SahBvh, layerDefault, sahAabbOverlap)

data LocomotionMode
  = LocoGround
  | LocoSwim
  | LocoFlight6DoF
  deriving stock (Eq, Ord, Show)

data KinematicMotorConfig = KinematicMotorConfig
  { kmcCapsuleRadius :: !Float
  , kmcCapsuleHeight :: !Float
  , kmcMaxSlopeDeg :: !Float
  , kmcStepHeightM :: !Float
  , kmcMaxSpeedMps :: !Float
  , kmcGravityMps2 :: !Float
  , kmcJumpSpeedMps :: !Float
  , kmcCoyoteTimeSec :: !Float
  , kmcJumpBufferSec :: !Float
  , kmcImpulseDamping :: !Float
  , kmcSubstepMaxMoveM :: !Float
  }
  deriving stock (Eq, Show)

defaultKinematicMotorConfig :: KinematicMotorConfig
defaultKinematicMotorConfig =
  KinematicMotorConfig
    { kmcCapsuleRadius = 0.35
    , kmcCapsuleHeight = 1.75
    , kmcMaxSlopeDeg = 46.0
    , kmcStepHeightM = 0.38
    , kmcMaxSpeedMps = 6.0
    , kmcGravityMps2 = -18.0
    , kmcJumpSpeedMps = 6.5
    , kmcCoyoteTimeSec = 0.12
    , kmcJumpBufferSec = 0.14
    , kmcImpulseDamping = 7.5
    , kmcSubstepMaxMoveM = 0.15
    }

data KinematicMotorInput = KinematicMotorInput
  { kmiMoveXz :: !(Float, Float)
  , kmiJumpPressed :: !Bool
  , kmiRootMotionDelta :: !Vec3
  }
  deriving stock (Eq, Show)

emptyKinematicMotorInput :: KinematicMotorInput
emptyKinematicMotorInput = KinematicMotorInput (0.0, 0.0) False v3Zero

data KinematicMotorStepReport = KinematicMotorStepReport
  { kmsrGrounded :: !Bool
  , kmsrSteppedUp :: !Bool
  , kmsrWallSlid :: !Bool
  , kmsrSlopeRejected :: !Bool
  , kmsrFloorSafetyClamped :: !Bool
  }
  deriving stock (Eq, Show)

data KinematicCharacterMotor = KinematicCharacterMotor
  { kcmPosition :: !Vec3
  , kcmVelocity :: !Vec3
  , kcmExternalImpulse :: !Vec3
  , kcmGrounded :: !Bool
  , kcmCoyoteTimerSec :: !Float
  , kcmJumpBufferSec :: !Float
  , kcmCoyoteTriggers :: !Int
  , kcmInputBufferTriggers :: !Int
  , kcmConfig :: !KinematicMotorConfig
  }
  deriving stock (Eq, Show)

mkKinematicMotor :: Vec3 -> KinematicMotorConfig -> KinematicCharacterMotor
mkKinematicMotor pos =
  KinematicCharacterMotor pos v3Zero v3Zero False 0.0 0.0 0 0

applyMotorImpulse :: Vec3 -> KinematicCharacterMotor -> KinematicCharacterMotor
applyMotorImpulse imp m = m {kcmExternalImpulse = v3Add m.kcmExternalImpulse imp}

actorAabbAt :: KinematicMotorConfig -> Vec3 -> Aabb
actorAabbAt cfg (Vec3 px py pz) =
  let r = cfg.kmcCapsuleRadius
   in Aabb (Vec3 (px - r) (py + 0.02) (pz - r)) (Vec3 (px + r) (py + cfg.kmcCapsuleHeight) (pz + r))

supportHeight :: KinematicMotorConfig -> Vec3 -> HeightField -> SahBvh -> (Float, Bool)
supportHeight cfg (Vec3 px py pz) hf bvh =
  let (baseY, baseClamped) = case sampleHeightBilinear hf px pz of
        Just y -> (y, False)
        Nothing -> (0.0, True)
      r = cfg.kmcCapsuleRadius * 0.92
      footQ =
        Aabb
          (Vec3 (px - r) (py - 0.35) (pz - r))
          (Vec3 (px + r) (py + cfg.kmcStepHeightM + 0.05) (pz + r))
      pick (by, cl) vol =
        let top = vol.cvAabb.aabbMax.v3y
         in if top <= py + cfg.kmcStepHeightM + 0.05 && top > by then (top, False) else (by, cl)
   in foldl' pick (baseY, baseClamped) (sahAabbOverlap footQ layerDefault bvh)

stepKinematicMotor ::
  LocomotionMode ->
  KinematicMotorInput ->
  HeightField ->
  SahBvh ->
  Float ->
  KinematicCharacterMotor ->
  (KinematicMotorStepReport, KinematicCharacterMotor)
stepKinematicMotor mode inp hf bvh dt m0 =
  let cfg = m0.kcmConfig
      speed = case mode of
        LocoGround -> cfg.kmcMaxSpeedMps
        LocoSwim -> cfg.kmcMaxSpeedMps * 0.6
        LocoFlight6DoF -> cfg.kmcMaxSpeedMps * 2.0
      jumpBuf1 =
        if inp.kmiJumpPressed
          then cfg.kmcJumpBufferSec
          else max 0.0 (m0.kcmJumpBufferSec - dt)
      coyote1 =
        if m0.kcmGrounded
          then cfg.kmcCoyoteTimeSec
          else max 0.0 (m0.kcmCoyoteTimerSec - dt)
      (mx, mz) = inp.kmiMoveXz
      magSq = mx * mx + mz * mz
      (nx, nz) = if magSq > 1.0 then let inv = 1.0 / sqrt magSq in (mx * inv, mz * inv) else (mx, mz)
      vx = nx * speed + m0.kcmExternalImpulse.v3x
      vz = nz * speed + m0.kcmExternalImpulse.v3z
      damp = exp (-(cfg.kmcImpulseDamping * dt))
      imp1 =
        let v = v3Scale damp m0.kcmExternalImpulse
         in if v3LengthSq v < 1e-5 then v3Zero else v
      didJump = jumpBuf1 > 0.0 && (m0.kcmGrounded || coyote1 > 0.0)
      vy1 = if didJump then cfg.kmcJumpSpeedMps else m0.kcmVelocity.v3y
      coyoteTrig1 = m0.kcmCoyoteTriggers + if didJump && not m0.kcmGrounded && coyote1 > 0.0 then 1 else 0
      bufTrig1 = m0.kcmInputBufferTriggers + if didJump && not inp.kmiJumpPressed then 1 else 0
      coyote2 = if didJump then 0.0 else coyote1
      jumpBuf2 = if didJump then 0.0 else jumpBuf1
      dx = vx * dt + inp.kmiRootMotionDelta.v3x
      dz = vz * dt + inp.kmiRootMotionDelta.v3z
      dist = sqrt (dx * dx + dz * dz)
      steps = max 1 (ceiling (dist / max 0.02 cfg.kmcSubstepMaxMoveM) :: Int)
      sdx = dx / fromIntegral steps
      sdz = dz / fromIntegral steps
      cosMaxSlope = cos (degreeToRadian cfg.kmcMaxSlopeDeg)
      substep (pos@(Vec3 px py pz), rep) _ =
        let cx = px + sdx
            cz = pz + sdz
            cand = Vec3 cx py cz
            hfN = sampleHeightFieldNormal hf cx cz
            curY = fromMaybe py (sampleHeightBilinear hf px pz)
            candY = fromMaybe curY (sampleHeightBilinear hf cx cz)
         in if hfN.v3y < cosMaxSlope && candY > curY + 1e-4
              then (pos, rep {kmsrSlopeRejected = True})
              else
                let hits = sahAabbOverlap (actorAabbAt cfg cand) layerDefault bvh
                 in if null hits
                      then (cand, rep)
                      else
                        let maxTop = foldl' (\acc v -> max acc v.cvAabb.aabbMax.v3y) (-(1.0 / 0.0)) hits
                            raised = Vec3 cx maxTop cz
                         in if maxTop <= py + cfg.kmcStepHeightM && null (sahAabbOverlap (actorAabbAt cfg raised) layerDefault bvh)
                              then (raised, rep {kmsrSteppedUp = True})
                              else
                                let tryX = Vec3 (px + sdx) py pz
                                    tryZ = Vec3 px py (pz + sdz)
                                    pos'
                                      | abs sdx > 1e-5 && null (sahAabbOverlap (actorAabbAt cfg tryX) layerDefault bvh) = tryX
                                      | abs sdz > 1e-5 && null (sahAabbOverlap (actorAabbAt cfg tryZ) layerDefault bvh) = tryZ
                                      | otherwise = pos
                                 in (pos', rep {kmsrWallSlid = True})
      rep0 = KinematicMotorStepReport False False False False False
      (Vec3 hx hy hz, rep1) = foldl' substep (m0.kcmPosition, rep0) [1 .. steps]
      vy2 = vy1 + cfg.kmcGravityMps2 * dt
      py2 = hy + vy2 * dt
      (groundY, clamped) = supportHeight cfg (Vec3 hx py2 hz) hf bvh
      (finalY, finalVy, grounded) =
        if py2 <= groundY + 0.04 && vy2 <= 0.0
          then (groundY, 0.0, True)
          else (py2, vy2, False)
      repF = rep1 {kmsrGrounded = grounded, kmsrFloorSafetyClamped = clamped}
      mF =
        m0
          { kcmPosition = Vec3 hx finalY hz
          , kcmVelocity = Vec3 vx finalVy vz
          , kcmExternalImpulse = imp1
          , kcmGrounded = grounded
          , kcmCoyoteTimerSec = coyote2
          , kcmJumpBufferSec = jumpBuf2
          , kcmCoyoteTriggers = coyoteTrig1
          , kcmInputBufferTriggers = bufTrig1
          }
   in (repF, mF)

stepKinematicMotorCutSafe ::
  LocomotionMode ->
  Float ->
  Vec2 ->
  Bool ->
  Vec3 ->
  CameraCutInputHold ->
  HeightField ->
  SahBvh ->
  Float ->
  KinematicCharacterMotor ->
  (KinematicMotorStepReport, KinematicCharacterMotor, CameraCutInputHold)
stepKinematicMotorCutSafe mode yawRad rawStick jumpPressed rootDelta hold0 hf bvh dt m0 =
  let (dir, hold1) = resolveCutSafeMoveDir yawRad rawStick hold0
      (rep, m1) =
        stepKinematicMotor mode (KinematicMotorInput (dir.v3x, dir.v3z) jumpPressed rootDelta) hf bvh dt m0
   in (rep, m1, hold1)

separateActorCapsules :: [(EntityId, Vec3, Float)] -> (Int, [(EntityId, Vec3, Float)])
separateActorCapsules input = goPair 0 0 input
 where
  n = length input
  replaceAt idx val xs = take idx xs <> [val] <> drop (idx + 1) xs
  goPair !seps i xs
    | i >= n = (seps, xs)
    | otherwise = goJ seps i (i + 1) xs
  goJ !seps i j xs
    | j >= n = goPair seps (i + 1) xs
    | otherwise = case (drop i xs, drop j xs) of
        ((ei, Vec3 ix iy iz, ir) : _, (ej, Vec3 jx jy jz, jr) : _) ->
          let dx = jx - ix
              dz = jz - iz
              minDist = ir + jr
              dSq = dx * dx + dz * dz
           in if dSq < minDist * minDist
                then
                  let d = max 1e-4 (sqrt dSq)
                      push = (minDist - d) * 0.5
                      nx = dx / d
                      nz = dz / d
                      a' = (ei, Vec3 (ix - nx * push) iy (iz - nz * push), ir)
                      b' = (ej, Vec3 (jx + nx * push) jy (jz + nz * push), jr)
                   in goJ (seps + 1) i (j + 1) (replaceAt j b' (replaceAt i a' xs))
                else goJ seps i (j + 1) xs
        _ -> goPair seps (i + 1) xs
