module Ubx.Core.Math.Bounds
  ( Transform (..)
  , identityTransform
  , transformToWorldMatrix
  , worldToCameraRelativeMatrix
  , lerpTransform
  , Aabb (..)
  , aabbCenter
  , aabbHalfExtents
  , aabbFromCenterHalf
  , transformAabb
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import GHC.Generics (Generic)
import Ubx.Core.Math.Coords (makeRotationMatrixYzx)
import Ubx.Core.Math.Vec

data Transform = Transform
  { trPosition :: !Vec3
  , trRotationYzx :: !Vec3
  , trScale :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance NFData Transform
instance ToJSON Transform
instance FromJSON Transform

identityTransform :: Transform
identityTransform = Transform v3Zero v3Zero v3One

transformToWorldMatrix :: Transform -> Mat4
transformToWorldMatrix tr =
  let r = makeRotationMatrixYzx tr.trRotationYzx.v3x tr.trRotationYzx.v3y tr.trRotationYzx.v3z
      s = mat4FromScale tr.trScale
      t = mat4FromTranslation tr.trPosition
   in mat4Mul t (mat4Mul r s)

-- | Computes camera-relative model matrix using Double subtraction before Float cast (`ADR-008`).
worldToCameraRelativeMatrix :: Vec3D -> Transform -> Mat4
worldToCameraRelativeMatrix camPosD tr =
  let rel = v3dToF (v3dSub (v3ToD tr.trPosition) camPosD)
      r = makeRotationMatrixYzx tr.trRotationYzx.v3x tr.trRotationYzx.v3y tr.trRotationYzx.v3z
      s = mat4FromScale tr.trScale
      t = mat4FromTranslation rel
   in mat4Mul t (mat4Mul r s)

lerpTransform :: Transform -> Transform -> Float -> Transform
lerpTransform a b t =
  Transform
    (v3Lerp a.trPosition b.trPosition t)
    (v3Lerp a.trRotationYzx b.trRotationYzx t)
    (v3Lerp a.trScale b.trScale t)

data Aabb = Aabb
  { aabbMin :: !Vec3
  , aabbMax :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance NFData Aabb
instance ToJSON Aabb
instance FromJSON Aabb

aabbCenter :: Aabb -> Vec3
aabbCenter (Aabb lo hi) = v3Scale 0.5 (v3Add lo hi)

aabbHalfExtents :: Aabb -> Vec3
aabbHalfExtents (Aabb lo hi) = v3Scale 0.5 (v3Sub hi lo)

aabbFromCenterHalf :: Vec3 -> Vec3 -> Aabb
aabbFromCenterHalf c h = Aabb (v3Sub c h) (v3Add c h)

-- | Arvo's fast AABB transformation by a 4x4 affine matrix.
transformAabb :: Mat4 -> Aabb -> Aabb
transformAabb (Mat4 c0 c1 c2 c3) (Aabb lo hi) =
  let stepAxis comp c0v c1v c2v c3v =
        let (x0, x1) = (c0v * lo.v3x, c0v * hi.v3x)
            (y0, y1) = (c1v * lo.v3y, c1v * hi.v3y)
            (z0, z1) = (c2v * lo.v3z, c2v * hi.v3z)
         in comp
              (min x0 x1 + min y0 y1 + min z0 z1 + c3v)
              (max x0 x1 + max y0 y1 + max z0 z1 + c3v)
      (minX, maxX) = stepAxis (,) c0.v4x c1.v4x c2.v4x c3.v4x
      (minY, maxY) = stepAxis (,) c0.v4y c1.v4y c2.v4y c3.v4y
      (minZ, maxZ) = stepAxis (,) c0.v4z c1.v4z c2.v4z c3.v4z
   in Aabb (Vec3 minX minY minZ) (Vec3 maxX maxY maxZ)
