-- | Pure Phase 7-F native `1.0x` 3D `DebugWire` line-segment & vertex builder (`IO 0%`).
module Ubx.Render.Passes.DebugWire
  ( DebugWireConfig (..)
  , defaultDebugWireConfig
  , buildDebugWireSegments
  , buildDebugWireVertices
  )
where

import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Aabb (..), Vec3 (..), Vec4 (..), v3Sub)
import Ubx.Core.Schema (DebugPrimitive (..))
import Ubx.Render.Vk.FullGfxTypes (DebugWireVertex (..))

data DebugWireConfig = DebugWireConfig
  { dwcEnabled :: !Bool
  , dwcDisplayWidth :: !Word32
  , dwcDisplayHeight :: !Word32
  }
  deriving stock (Eq, Show, Generic)

defaultDebugWireConfig :: Word32 -> Word32 -> DebugWireConfig
defaultDebugWireConfig = DebugWireConfig True

aabbEdges :: Aabb -> Vec3 -> Vec4 -> [(Vec3, Vec3, Vec4)]
aabbEdges (Aabb mn mx) camPos col =
  let Vec3 x0 y0 z0 = v3Sub mn camPos
      Vec3 x1 y1 z1 = v3Sub mx camPos
      c0 = Vec3 x0 y0 z0
      c1 = Vec3 x1 y0 z0
      c2 = Vec3 x1 y1 z0
      c3 = Vec3 x0 y1 z0
      c4 = Vec3 x0 y0 z1
      c5 = Vec3 x1 y0 z1
      c6 = Vec3 x1 y1 z1
      c7 = Vec3 x0 y1 z1
   in [ (c0, c1, col)
      , (c1, c2, col)
      , (c2, c3, col)
      , (c3, c0, col)
      , (c4, c5, col)
      , (c5, c6, col)
      , (c6, c7, col)
      , (c7, c4, col)
      , (c0, c4, col)
      , (c1, c5, col)
      , (c2, c6, col)
      , (c3, c7, col)
      ]

sphereAxes :: Vec3 -> Float -> Vec3 -> Vec4 -> [(Vec3, Vec3, Vec4)]
sphereAxes center radius camPos col =
  let Vec3 cx cy cz = v3Sub center camPos
      segs = 16 :: Int
      step i =
        let a0 = (fromIntegral i / fromIntegral segs) * (2.0 * pi) :: Float
            a1 = (fromIntegral (i + 1) / fromIntegral segs) * (2.0 * pi) :: Float
            (s0, c0) = (sin a0, cos a0)
            (s1, c1) = (sin a1, cos a1)
         in [ (Vec3 (cx + c0 * radius) (cy + s0 * radius) cz, Vec3 (cx + c1 * radius) (cy + s1 * radius) cz, col)
            , (Vec3 (cx + c0 * radius) cy (cz + s0 * radius), Vec3 (cx + c1 * radius) cy (cz + s1 * radius), col)
            , (Vec3 cx (cy + c0 * radius) (cz + s0 * radius), Vec3 cx (cy + c1 * radius) (cz + s1 * radius), col)
            ]
   in concatMap step [0 .. segs - 1]

-- | Converts `DebugPrimitive`s plus optional selected AABB into camera-relative line segments.
buildDebugWireSegments :: [DebugPrimitive] -> Vec3 -> Maybe Aabb -> [(Vec3, Vec3, Vec4)]
buildDebugWireSegments prims camPos mSelected =
  let toSegs (DebugLine a b col) = [(v3Sub a camPos, v3Sub b camPos, col)]
      toSegs (DebugAabb box col) = aabbEdges box camPos col
      toSegs (DebugSphere ctr rad col) = sphereAxes ctr rad camPos col
      selSegs = case mSelected of
        Nothing -> []
        Just (Aabb (Vec3 x0 y0 z0) (Vec3 x1 y1 z1)) ->
          let p = 0.08
              expanded = Aabb (Vec3 (x0 - p) (y0 - p) (z0 - p)) (Vec3 (x1 + p) (y1 + p) (z1 + p))
           in aabbEdges expanded camPos (Vec4 1.0 0.85 0.15 1.0)
   in concatMap toSegs prims <> selSegs

-- | Flattens camera-relative segments into `LINE_LIST` vertices matching `debug_wire.slang` (`28B`).
buildDebugWireVertices :: [DebugPrimitive] -> Vec3 -> Maybe Aabb -> [DebugWireVertex]
buildDebugWireVertices prims camPos mSelected =
  concatMap (\(a, b, col) -> [DebugWireVertex a col, DebugWireVertex b col]) $
    buildDebugWireSegments prims camPos mSelected
