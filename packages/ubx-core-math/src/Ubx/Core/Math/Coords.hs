-- | Coordinate system, intrinsic Y-Z-X Euler, LH Reversed-Z Vulkan projections,
-- and glTF RH->LH conversions matching `ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md`.
module Ubx.Core.Math.Coords
  ( degreeToRadian
  , radianToDegree
  , forwardXz
  , normalizedDiffRadian
  , makeRotationMatrixYzx
  , decomposePitchYawRollYzx
  , eulerYzxToQuat
  , lookAtLh
  , perspectiveLhReverseZVk
  , orthographicLhReverseZVk
  , convertGltfStaticMatrixRhToLh
  , convertGltfBoneMatrixRhToLh
  , convertGltfPosRhToLh
  , convertGltfBoneTrsRhToLh
  )
where

import Ubx.Core.Math.Vec

degreeToRadian :: Float -> Float
degreeToRadian deg = deg * (pi / 180.0)

radianToDegree :: Float -> Float
radianToDegree rad = rad * (180.0 / pi)

-- | Forward XZ direction for yaw=0 -> (0, 0, +1).
forwardXz :: Float -> Vec3
forwardXz yaw = Vec3 (sin yaw) 0.0 (cos yaw)

normalizedDiffRadian :: Float -> Float -> Float
normalizedDiffRadian a b =
  let twoPi = 2.0 * pi
      d = b - a + pi
      wrapped = d - twoPi * fromIntegral (floor (d / twoPi) :: Int)
   in wrapped - pi

-- | Intrinsic Y-Z-X rotation matrix: R = R_y(yaw) * R_z(roll) * R_x(pitch).
makeRotationMatrixYzx :: Float -> Float -> Float -> Mat4
makeRotationMatrixYzx pitch yaw roll =
  let ch = cos yaw
      sh = sin yaw
      ca = cos roll
      sa = sin roll
      cb = cos pitch
      sb = sin pitch
   in Mat4
        (Vec4 (ch * ca) sa (-(sh * ca)) 0.0)
        (Vec4 (sh * sb - ch * sa * cb) (ca * cb) (sh * sa * cb + ch * sb) 0.0)
        (Vec4 (ch * sa * sb + sh * cb) (-(ca * sb)) (-(sh * sa * sb) + ch * cb) 0.0)
        (Vec4 0.0 0.0 0.0 1.0)

clampF :: Float -> Float -> Float -> Float
clampF lo hi x = max lo (min hi x)

-- | Decomposes a matrix into `(pitch, yaw, roll)` matching 'makeRotationMatrixYzx'.
decomposePitchYawRollYzx :: Mat4 -> Vec3
decomposePitchYawRollYzx m =
  let Vec3 c0x c0y c0z = safeNormalize (Vec3 m.mCol0.v4x m.mCol0.v4y m.mCol0.v4z)
      Vec3 _ c1y _ = safeNormalize (Vec3 m.mCol1.v4x m.mCol1.v4y m.mCol1.v4z)
      Vec3 c2x c2y c2z = safeNormalize (Vec3 m.mCol2.v4x m.mCol2.v4y m.mCol2.v4z)
      sinRoll = clampF (-1.0) 1.0 c0y
      roll = asin sinRoll
      (pitch, yaw) =
        if 1.0 - abs sinRoll > 1e-6
          then (atan2 (-c2y) c1y, atan2 (-c0z) c0x)
          else (0.0, atan2 c2x c2z)
   in Vec3 pitch yaw roll

eulerYzxToQuat :: Float -> Float -> Float -> Quat
eulerYzxToQuat pitch yaw roll =
  let qY = Quat (cos (yaw * 0.5)) 0 (sin (yaw * 0.5)) 0
      qZ = Quat (cos (roll * 0.5)) 0 0 (sin (roll * 0.5))
      qX = Quat (cos (pitch * 0.5)) (sin (pitch * 0.5)) 0 0
   in quatMul qY (quatMul qZ qX)

-- | Left-handed look-at view matrix (+Z points from eye toward target).
lookAtLh :: Vec3 -> Vec3 -> Vec3 -> Mat4
lookAtLh eye target up =
  let f = safeNormalize (v3Sub target eye)
      s = safeNormalize (v3Cross up f)
      u = v3Cross f s
   in Mat4
        (Vec4 s.v3x u.v3x f.v3x 0.0)
        (Vec4 s.v3y u.v3y f.v3y 0.0)
        (Vec4 s.v3z u.v3z f.v3z 0.0)
        (Vec4 (-(v3Dot s eye)) (-(v3Dot u eye)) (-(v3Dot f eye)) 1.0)

-- | LH Vulkan perspective projection with Y-flip and Reversed-Z (near -> 1.0, far -> 0.0).
perspectiveLhReverseZVk :: Float -> Float -> Float -> Float -> Mat4
perspectiveLhReverseZVk aspect fovDeg near far =
  let tanHalf = tan (degreeToRadian (fovDeg * 0.5))
      invDiff = 1.0 / (near - far)
   in Mat4
        (Vec4 (1.0 / (tanHalf * aspect)) 0.0 0.0 0.0)
        (Vec4 0.0 (-(1.0 / tanHalf)) 0.0 0.0)
        (Vec4 0.0 0.0 (near * invDiff) 1.0)
        (Vec4 0.0 0.0 (-((near * far) * invDiff)) 0.0)

-- | LH Vulkan orthographic projection with Y-flip and Reversed-Z (near -> 1.0, far -> 0.0).
orthographicLhReverseZVk :: Float -> Float -> Float -> Float -> Float -> Float -> Mat4
orthographicLhReverseZVk left right bottom top near far =
  Mat4
    (Vec4 (2.0 / (right - left)) 0.0 0.0 0.0)
    (Vec4 0.0 (2.0 / (bottom - top)) 0.0 0.0)
    (Vec4 0.0 0.0 (1.0 / (near - far)) 0.0)
    ( Vec4
        (-((right + left) / (right - left)))
        (-((bottom + top) / (bottom - top)))
        (-(far / (near - far)))
        1.0
    )

-- | Converts a glTF RH static matrix to LH via F * M (negates row 2).
convertGltfStaticMatrixRhToLh :: Mat4 -> Mat4
convertGltfStaticMatrixRhToLh (Mat4 c0 c1 c2 c3) =
  let negZ (Vec4 x y z w) = Vec4 x y (-z) w
   in Mat4 (negZ c0) (negZ c1) (negZ c2) (negZ c3)

-- | Converts a glTF RH bone/inverse-bind matrix to LH via similarity transform @F * M * F@,
-- where @F = diag(1, 1, -1, 1)@, preserving @det > 0@ and matrix inversion.
convertGltfBoneMatrixRhToLh :: Mat4 -> Mat4
convertGltfBoneMatrixRhToLh (Mat4 (Vec4 a0 a1 a2 a3) (Vec4 b0 b1 b2 b3) (Vec4 c0 c1 c2 c3) (Vec4 d0 d1 d2 d3)) =
  Mat4
    (Vec4 a0 a1 (-a2) a3)
    (Vec4 b0 b1 (-b2) b3)
    (Vec4 (-c0) (-c1) c2 (-c3))
    (Vec4 d0 d1 (-d2) d3)

convertGltfPosRhToLh :: Vec3 -> Vec3
convertGltfPosRhToLh (Vec3 x y z) = Vec3 x y (-z)

convertGltfBoneTrsRhToLh :: (Vec3, Quat, Vec3) -> (Vec3, Quat, Vec3)
convertGltfBoneTrsRhToLh (Vec3 tx ty tz, Quat qw0 qx0 qy0 qz0, s) =
  (Vec3 tx ty (-tz), Quat qw0 (-qx0) (-qy0) qz0, s)
