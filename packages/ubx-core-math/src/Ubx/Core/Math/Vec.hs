module Ubx.Core.Math.Vec
  ( Vec2 (..)
  , Vec3 (..)
  , Vec4 (..)
  , Vec3D (..)
  , Quat (..)
  , Mat4 (..)
  , v2Zero
  , v3Zero
  , v3One
  , v3Right
  , v3Up
  , v3Forward
  , v3Add
  , v3Sub
  , v3Scale
  , v3Dot
  , v3Cross
  , v3LengthSq
  , v3Length
  , safeNormalize
  , v3Lerp
  , v3Min
  , v3Max
  , v3ToD
  , v3dToF
  , v3dSub
  , v3dAdd
  , mat4Identity
  , mat4FromColumns
  , mat4Mul
  , mat4MulVec4
  , mat4TransformPoint
  , mat4ToColList
  , mat4FromTranslation
  , mat4FromScale
  , mat4Determinant
  , mat4Inverse
  , quatIdentity
  , quatDot
  , quatConjugate
  , quatRotateVec3
  , quatSlerp
  , quatMul
  , quatNormalize
  , quatFromAxisAngle
  , mat4ToQuat
  , quatToMat4
  , canonicalizeFloat
  , canonicalizeDouble
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import GHC.Generics (Generic)

data Vec2 = Vec2
  { v2x :: {-# UNPACK #-} !Float
  , v2y :: {-# UNPACK #-} !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData Vec2
instance ToJSON Vec2 where
  toJSON (Vec2 x y) = toJSON [x, y]
instance FromJSON Vec2 where
  parseJSON v = do
    xs <- parseJSON v
    case xs of
      [x, y] -> pure (Vec2 x y)
      _ -> fail "Vec2 expects array of length 2"

data Vec3 = Vec3
  { v3x :: {-# UNPACK #-} !Float
  , v3y :: {-# UNPACK #-} !Float
  , v3z :: {-# UNPACK #-} !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData Vec3
instance ToJSON Vec3 where
  toJSON (Vec3 x y z) = toJSON [x, y, z]
instance FromJSON Vec3 where
  parseJSON v = do
    xs <- parseJSON v
    case xs of
      [x, y, z] -> pure (Vec3 x y z)
      _ -> fail "Vec3 expects array of length 3"

data Vec4 = Vec4
  { v4x :: {-# UNPACK #-} !Float
  , v4y :: {-# UNPACK #-} !Float
  , v4z :: {-# UNPACK #-} !Float
  , v4w :: {-# UNPACK #-} !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData Vec4
instance ToJSON Vec4 where
  toJSON (Vec4 x y z w) = toJSON [x, y, z, w]
instance FromJSON Vec4 where
  parseJSON v = do
    xs <- parseJSON v
    case xs of
      [x, y, z, w] -> pure (Vec4 x y z w)
      _ -> fail "Vec4 expects array of length 4"

data Vec3D = Vec3D
  { vdX :: {-# UNPACK #-} !Double
  , vdY :: {-# UNPACK #-} !Double
  , vdZ :: {-# UNPACK #-} !Double
  }
  deriving stock (Eq, Show, Generic)

instance NFData Vec3D

data Quat = Quat
  { qw :: {-# UNPACK #-} !Float
  , qx :: {-# UNPACK #-} !Float
  , qy :: {-# UNPACK #-} !Float
  , qz :: {-# UNPACK #-} !Float
  }
  deriving stock (Eq, Show, Generic)

instance NFData Quat

-- | Serialized as @[qx, qy, qz, qw]@ matching the glTF 2.0 @xyzw@ convention.
instance ToJSON Quat where
  toJSON (Quat w x y z) = toJSON [x, y, z, w]

instance FromJSON Quat where
  parseJSON v = do
    xs <- parseJSON v
    case xs of
      [x, y, z, w] -> pure (Quat w x y z)
      _ -> fail "Quat expects array of length 4 [qx, qy, qz, qw]"

-- | Column-major 4x4 matrix (64 bytes, matching Vulkan/GLSL/Slang & `ASSET_FORMAT_SPEC.md`).
data Mat4 = Mat4
  { mCol0 :: !Vec4
  , mCol1 :: !Vec4
  , mCol2 :: !Vec4
  , mCol3 :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

instance NFData Mat4

instance ToJSON Mat4 where
  toJSON m = toJSON [m.mCol0, m.mCol1, m.mCol2, m.mCol3]

instance FromJSON Mat4 where
  parseJSON v = do
    cols <- parseJSON v
    case cols of
      [c0, c1, c2, c3] -> pure (Mat4 c0 c1 c2 c3)
      _ -> fail "Mat4 expects 4 column Vec4 arrays"

instance Storable Vec4 where
  sizeOf _ = 16
  alignment _ = 4
  peek ptr = do
    let p = castPtr ptr
    Vec4 <$> peekElemOff p 0 <*> peekElemOff p 1 <*> peekElemOff p 2 <*> peekElemOff p 3
  poke ptr (Vec4 x y z w) = do
    let p = castPtr ptr
    pokeElemOff p 0 x
    pokeElemOff p 1 y
    pokeElemOff p 2 z
    pokeElemOff p 3 w

instance Storable Mat4 where
  sizeOf _ = 64
  alignment _ = 4
  peek ptr = do
    let p = castPtr ptr
    Mat4 <$> peekElemOff p 0 <*> peekElemOff p 1 <*> peekElemOff p 2 <*> peekElemOff p 3
  poke ptr (Mat4 c0 c1 c2 c3) = do
    let p = castPtr ptr
    pokeElemOff p 0 c0
    pokeElemOff p 1 c1
    pokeElemOff p 2 c2
    pokeElemOff p 3 c3

v2Zero :: Vec2
v2Zero = Vec2 0 0

v3Zero, v3One, v3Right, v3Up, v3Forward :: Vec3
v3Zero = Vec3 0 0 0
v3One = Vec3 1 1 1
v3Right = Vec3 1 0 0
v3Up = Vec3 0 1 0
v3Forward = Vec3 0 0 1

v3Add, v3Sub :: Vec3 -> Vec3 -> Vec3
v3Add (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (ax + bx) (ay + by) (az + bz)
v3Sub (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (ax - bx) (ay - by) (az - bz)

v3Scale :: Float -> Vec3 -> Vec3
v3Scale s (Vec3 x y z) = Vec3 (x * s) (y * s) (z * s)

v3Dot :: Vec3 -> Vec3 -> Float
v3Dot (Vec3 ax ay az) (Vec3 bx by bz) = ax * bx + ay * by + az * bz

v3Cross :: Vec3 -> Vec3 -> Vec3
v3Cross (Vec3 ax ay az) (Vec3 bx by bz) =
  Vec3 (ay * bz - az * by) (az * bx - ax * bz) (ax * by - ay * bx)

v3LengthSq :: Vec3 -> Float
v3LengthSq v = v3Dot v v

v3Length :: Vec3 -> Float
v3Length = sqrt . v3LengthSq

safeNormalize :: Vec3 -> Vec3
safeNormalize v =
  let lenSq = v3LengthSq v
   in if lenSq > 1e-12 then v3Scale (1.0 / sqrt lenSq) v else v3Zero

v3Lerp :: Vec3 -> Vec3 -> Float -> Vec3
v3Lerp a b t = v3Add (v3Scale (1.0 - t) a) (v3Scale t b)

v3Min, v3Max :: Vec3 -> Vec3 -> Vec3
v3Min (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (min ax bx) (min ay by) (min az bz)
v3Max (Vec3 ax ay az) (Vec3 bx by bz) = Vec3 (max ax bx) (max ay by) (max az bz)

v3ToD :: Vec3 -> Vec3D
v3ToD (Vec3 x y z) = Vec3D (realToFrac x) (realToFrac y) (realToFrac z)

v3dToF :: Vec3D -> Vec3
v3dToF (Vec3D x y z) = Vec3 (realToFrac x) (realToFrac y) (realToFrac z)

v3dSub, v3dAdd :: Vec3D -> Vec3D -> Vec3D
v3dSub (Vec3D ax ay az) (Vec3D bx by bz) = Vec3D (ax - bx) (ay - by) (az - bz)
v3dAdd (Vec3D ax ay az) (Vec3D bx by bz) = Vec3D (ax + bx) (ay + by) (az + bz)

mat4Identity :: Mat4
mat4Identity =
  Mat4
    (Vec4 1 0 0 0)
    (Vec4 0 1 0 0)
    (Vec4 0 0 1 0)
    (Vec4 0 0 0 1)

mat4FromColumns :: Vec4 -> Vec4 -> Vec4 -> Vec4 -> Mat4
mat4FromColumns = Mat4

mat4MulVec4 :: Mat4 -> Vec4 -> Vec4
mat4MulVec4 (Mat4 c0 c1 c2 c3) (Vec4 x y z w) =
  Vec4
    (c0.v4x * x + c1.v4x * y + c2.v4x * z + c3.v4x * w)
    (c0.v4y * x + c1.v4y * y + c2.v4y * z + c3.v4y * w)
    (c0.v4z * x + c1.v4z * y + c2.v4z * z + c3.v4z * w)
    (c0.v4w * x + c1.v4w * y + c2.v4w * z + c3.v4w * w)

mat4Mul :: Mat4 -> Mat4 -> Mat4
mat4Mul a (Mat4 b0 b1 b2 b3) =
  Mat4 (mat4MulVec4 a b0) (mat4MulVec4 a b1) (mat4MulVec4 a b2) (mat4MulVec4 a b3)

mat4TransformPoint :: Mat4 -> Vec3 -> Vec3
mat4TransformPoint m (Vec3 x y z) =
  let r = mat4MulVec4 m (Vec4 x y z 1.0)
   in Vec3 r.v4x r.v4y r.v4z

mat4ToColList :: Mat4 -> [Float]
mat4ToColList (Mat4 c0 c1 c2 c3) =
  concatMap (\(Vec4 x y z w) -> [x, y, z, w]) [c0, c1, c2, c3]

mat4FromTranslation :: Vec3 -> Mat4
mat4FromTranslation (Vec3 x y z) =
  Mat4
    (Vec4 1 0 0 0)
    (Vec4 0 1 0 0)
    (Vec4 0 0 1 0)
    (Vec4 x y z 1)

mat4FromScale :: Vec3 -> Mat4
mat4FromScale (Vec3 sx sy sz) =
  Mat4
    (Vec4 sx 0 0 0)
    (Vec4 0 sy 0 0)
    (Vec4 0 0 sz 0)
    (Vec4 0 0 0 1)

-- | Exact 4x4 matrix determinant using double-precision cofactor expansion.
-- Column-major layout matches `Mat4` (`mCol0..mCol3`).
mat4Determinant :: Mat4 -> Float
mat4Determinant (Mat4 (Vec4 m0 m1 m2 m3) (Vec4 m4 m5 m6 m7) (Vec4 m8 m9 m10 m11) (Vec4 m12 m13 m14 m15)) =
  let a0 = realToFrac m0 :: Double
      a1 = realToFrac m1 :: Double
      a2 = realToFrac m2 :: Double
      a3 = realToFrac m3 :: Double
      a4 = realToFrac m4 :: Double
      a5 = realToFrac m5 :: Double
      a6 = realToFrac m6 :: Double
      a7 = realToFrac m7 :: Double
      a8 = realToFrac m8 :: Double
      a9 = realToFrac m9 :: Double
      a10 = realToFrac m10 :: Double
      a11 = realToFrac m11 :: Double
      a12 = realToFrac m12 :: Double
      a13 = realToFrac m13 :: Double
      a14 = realToFrac m14 :: Double
      a15 = realToFrac m15 :: Double
      i0 = a5 * a10 * a15 - a5 * a11 * a14 - a9 * a6 * a15 + a9 * a7 * a14 + a13 * a6 * a11 - a13 * a7 * a10
      i4 =
        (-a4) * a10 * a15 + a4 * a11 * a14 + a8 * a6 * a15 - a8 * a7 * a14 - a12 * a6 * a11 + a12 * a7 * a10
      i8 = a4 * a9 * a15 - a4 * a11 * a13 - a8 * a5 * a15 + a8 * a7 * a13 + a12 * a5 * a11 - a12 * a7 * a9
      i12 =
        (-a4) * a9 * a14 + a4 * a10 * a13 + a8 * a5 * a14 - a8 * a6 * a13 - a12 * a5 * a10 + a12 * a6 * a9
   in realToFrac (a0 * i0 + a1 * i4 + a2 * i8 + a3 * i12)

-- | Exact 4x4 matrix inverse using double-precision cofactor expansion.
-- Column-major layout matches `Mat4` (`mCol0..mCol3`).
mat4Inverse :: Mat4 -> Maybe Mat4
mat4Inverse (Mat4 (Vec4 m0 m1 m2 m3) (Vec4 m4 m5 m6 m7) (Vec4 m8 m9 m10 m11) (Vec4 m12 m13 m14 m15)) =
  let a0 = realToFrac m0 :: Double
      a1 = realToFrac m1 :: Double
      a2 = realToFrac m2 :: Double
      a3 = realToFrac m3 :: Double
      a4 = realToFrac m4 :: Double
      a5 = realToFrac m5 :: Double
      a6 = realToFrac m6 :: Double
      a7 = realToFrac m7 :: Double
      a8 = realToFrac m8 :: Double
      a9 = realToFrac m9 :: Double
      a10 = realToFrac m10 :: Double
      a11 = realToFrac m11 :: Double
      a12 = realToFrac m12 :: Double
      a13 = realToFrac m13 :: Double
      a14 = realToFrac m14 :: Double
      a15 = realToFrac m15 :: Double
      i0 = a5 * a10 * a15 - a5 * a11 * a14 - a9 * a6 * a15 + a9 * a7 * a14 + a13 * a6 * a11 - a13 * a7 * a10
      i4 =
        (-a4) * a10 * a15 + a4 * a11 * a14 + a8 * a6 * a15 - a8 * a7 * a14 - a12 * a6 * a11 + a12 * a7 * a10
      i8 = a4 * a9 * a15 - a4 * a11 * a13 - a8 * a5 * a15 + a8 * a7 * a13 + a12 * a5 * a11 - a12 * a7 * a9
      i12 =
        (-a4) * a9 * a14 + a4 * a10 * a13 + a8 * a5 * a14 - a8 * a6 * a13 - a12 * a5 * a10 + a12 * a6 * a9
      i1 =
        (-a1) * a10 * a15 + a1 * a11 * a14 + a9 * a2 * a15 - a9 * a3 * a14 - a13 * a2 * a11 + a13 * a3 * a10
      i5 = a0 * a10 * a15 - a0 * a11 * a14 - a8 * a2 * a15 + a8 * a3 * a14 + a12 * a2 * a11 - a12 * a3 * a10
      i9 =
        (-a0) * a9 * a15 + a0 * a11 * a13 + a8 * a1 * a15 - a8 * a3 * a13 - a12 * a1 * a11 + a12 * a3 * a9
      i13 = a0 * a9 * a14 - a0 * a10 * a13 - a8 * a1 * a14 + a8 * a2 * a13 + a12 * a1 * a10 - a12 * a2 * a9
      i2 = a1 * a6 * a15 - a1 * a7 * a14 - a5 * a2 * a15 + a5 * a3 * a14 + a13 * a2 * a7 - a13 * a3 * a6
      i6 = (-a0) * a6 * a15 + a0 * a7 * a14 + a4 * a2 * a15 - a4 * a3 * a14 - a12 * a2 * a7 + a12 * a3 * a6
      i10 = a0 * a5 * a15 - a0 * a7 * a13 - a4 * a1 * a15 + a4 * a3 * a13 + a12 * a1 * a7 - a12 * a3 * a5
      i14 = (-a0) * a5 * a14 + a0 * a6 * a13 + a4 * a1 * a14 - a4 * a2 * a13 - a12 * a1 * a6 + a12 * a2 * a5
      i3 = (-a1) * a6 * a11 + a1 * a7 * a10 + a5 * a2 * a11 - a5 * a3 * a10 - a9 * a2 * a7 + a9 * a3 * a6
      i7 = a0 * a6 * a11 - a0 * a7 * a10 - a4 * a2 * a11 + a4 * a3 * a10 + a8 * a2 * a7 - a8 * a3 * a6
      i11 = (-a0) * a5 * a11 + a0 * a7 * a9 + a4 * a1 * a11 - a4 * a3 * a9 - a8 * a1 * a7 + a8 * a3 * a5
      i15 = a0 * a5 * a10 - a0 * a6 * a9 - a4 * a1 * a10 + a4 * a2 * a9 + a8 * a1 * a6 - a8 * a2 * a5
      det = a0 * i0 + a1 * i4 + a2 * i8 + a3 * i12
   in if abs det < 1.0e-12
        then Nothing
        else
          let invD = 1.0 / det
              f x = realToFrac (x * invD) :: Float
           in Just $
                Mat4
                  (Vec4 (f i0) (f i1) (f i2) (f i3))
                  (Vec4 (f i4) (f i5) (f i6) (f i7))
                  (Vec4 (f i8) (f i9) (f i10) (f i11))
                  (Vec4 (f i12) (f i13) (f i14) (f i15))

quatIdentity :: Quat
quatIdentity = Quat 1 0 0 0

quatDot :: Quat -> Quat -> Float
quatDot (Quat w1 x1 y1 z1) (Quat w2 x2 y2 z2) =
  w1 * w2 + x1 * x2 + y1 * y2 + z1 * z2

quatConjugate :: Quat -> Quat
quatConjugate (Quat w x y z) = Quat w (-x) (-y) (-z)

quatRotateVec3 :: Quat -> Vec3 -> Vec3
quatRotateVec3 q (Vec3 vx vy vz) =
  let u = quatNormalize q
      p = Quat 0 vx vy vz
      r = quatMul (quatMul u p) (quatConjugate u)
   in Vec3 r.qx r.qy r.qz

-- | Shortest-path spherical linear interpolation between two quaternions.
quatSlerp :: Quat -> Quat -> Float -> Quat
quatSlerp qa qb tRaw =
  let t = max 0.0 (min 1.0 tRaw)
      a = quatNormalize qa
      b0@(Quat bw bx by bz) = quatNormalize qb
      d0 = quatDot a b0
      (d, b) = if d0 < 0.0 then (-d0, Quat (-bw) (-bx) (-by) (-bz)) else (d0, b0)
   in if d > 0.9995
        then
          quatNormalize $
            Quat
              (a.qw + t * (b.qw - a.qw))
              (a.qx + t * (b.qx - a.qx))
              (a.qy + t * (b.qy - a.qy))
              (a.qz + t * (b.qz - a.qz))
        else
          let theta0 = acos (max (-1.0) (min 1.0 d))
              sinTheta0 = sin theta0
              s0 = sin ((1.0 - t) * theta0) / sinTheta0
              s1 = sin (t * theta0) / sinTheta0
           in quatNormalize $
                Quat
                  (s0 * a.qw + s1 * b.qw)
                  (s0 * a.qx + s1 * b.qx)
                  (s0 * a.qy + s1 * b.qy)
                  (s0 * a.qz + s1 * b.qz)

quatMul :: Quat -> Quat -> Quat
quatMul (Quat w1 x1 y1 z1) (Quat w2 x2 y2 z2) =
  Quat
    (w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2)
    (w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2)
    (w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2)
    (w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2)

quatNormalize :: Quat -> Quat
quatNormalize q@(Quat w x y z) =
  let mag = sqrt (w * w + x * x + y * y + z * z)
   in if mag > 1e-6 then Quat (w / mag) (x / mag) (y / mag) (z / mag) else q

quatFromAxisAngle :: Vec3 -> Float -> Quat
quatFromAxisAngle axis angleRad =
  let u = safeNormalize axis
   in if v3LengthSq u <= 1e-12
        then quatIdentity
        else
          let half = angleRad * 0.5
              s = sin half
           in quatNormalize (Quat (cos half) (u.v3x * s) (u.v3y * s) (u.v3z * s))

-- | Orthonormalized Shepperd trace conversion matching column-major 'quatToMat4'.
mat4ToQuat :: Mat4 -> Quat
mat4ToQuat (Mat4 c0 c1 c2 _) =
  let Vec3 m00 m10 m20 = safeNormalize (Vec3 c0.v4x c0.v4y c0.v4z)
      Vec3 m01 m11 m21 = safeNormalize (Vec3 c1.v4x c1.v4y c1.v4z)
      Vec3 m02 m12 m22 = safeNormalize (Vec3 c2.v4x c2.v4y c2.v4z)
      tr = m00 + m11 + m22
   in quatNormalize $
        if tr > 0.0
          then
            let s = 0.5 / sqrt (tr + 1.0)
             in Quat (0.25 / s) ((m21 - m12) * s) ((m02 - m20) * s) ((m10 - m01) * s)
          else
            if m00 > m11 && m00 > m22
              then
                let s = 2.0 * sqrt (max 1e-12 (1.0 + m00 - m11 - m22))
                 in Quat ((m21 - m12) / s) (0.25 * s) ((m01 + m10) / s) ((m02 + m20) / s)
              else
                if m11 > m22
                  then
                    let s = 2.0 * sqrt (max 1e-12 (1.0 + m11 - m00 - m22))
                     in Quat ((m02 - m20) / s) ((m01 + m10) / s) (0.25 * s) ((m12 + m21) / s)
                  else
                    let s = 2.0 * sqrt (max 1e-12 (1.0 + m22 - m00 - m11))
                     in Quat ((m10 - m01) / s) ((m02 + m20) / s) ((m12 + m21) / s) (0.25 * s)

quatToMat4 :: Quat -> Mat4
quatToMat4 q =
  let Quat w x y z = quatNormalize q
      xx = x * x
      yy = y * y
      zz = z * z
      xy = x * y
      xz = x * z
      yz = y * z
      wx = w * x
      wy = w * y
      wz = w * z
   in Mat4
        (Vec4 (1 - 2 * (yy + zz)) (2 * (xy + wz)) (2 * (xz - wy)) 0)
        (Vec4 (2 * (xy - wz)) (1 - 2 * (xx + zz)) (2 * (yz + wx)) 0)
        (Vec4 (2 * (xz + wy)) (2 * (yz - wx)) (1 - 2 * (xx + yy)) 0)
        (Vec4 0 0 0 1)

canonicalizeFloat :: Float -> Float
canonicalizeFloat f = if f == 0.0 then 0.0 else f
{-# INLINE canonicalizeFloat #-}

canonicalizeDouble :: Double -> Double
canonicalizeDouble d = if d == 0.0 then 0.0 else d
{-# INLINE canonicalizeDouble #-}
