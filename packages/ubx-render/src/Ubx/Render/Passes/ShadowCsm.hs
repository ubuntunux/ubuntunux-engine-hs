-- | Camera-Relative Texel-Snapped CSM + DPSM Point-Shadow Atlas math (`Phase 7-C`).
module Ubx.Render.Passes.ShadowCsm
  ( TexelSnappedCsmCascades (..)
  , buildTexelSnappedCsmCascades
  , DpsmShadowAtlasLayout (..)
  , newDpsmAtlasLayout
  , dpsmTileUvRect
  )
where

import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( Mat4
  , Vec3 (..)
  , Vec4 (..)
  , lookAtLh
  , mat4Mul
  , mat4MulVec4
  , orthographicLhReverseZVk
  , safeNormalize
  , v3Scale
  , v3Zero
  )

data TexelSnappedCsmCascades = TexelSnappedCsmCascades
  { tsccSplitDepthsM :: ![Float]
  , tsccCascadeMatrices :: ![Mat4]
  , tsccWorldTexelSizes :: ![Float]
  }
  deriving stock (Eq, Show, Generic)

buildTexelSnappedCsmCascades ::
  Vec3 ->
  Vec3 ->
  Float ->
  Float ->
  Float ->
  Word32 ->
  TexelSnappedCsmCascades
buildTexelSnappedCsmCascades sunDir camWorldPos near far lambda cascadeRes =
  let l = max 0.0 (min 1.0 lambda)
      res = fromIntegral (max 64 cascadeRes) :: Float
      dir = safeNormalize sunDir
      up = if abs dir.v3y > 0.9 then Vec3 0.0 0.0 1.0 else Vec3 0.0 1.0 0.0
      buildOne i =
        let p = fromIntegral (i + 1) / 4.0 :: Float
            logS = near * ((far / max 0.01 near) ** p)
            uniS = near + (far - near) * p
            radius = uniS * (1.0 - l) + logS * l
            texelSize = (radius * 2.0) / res
            viewBase = lookAtLh (v3Scale (radius * 1.5) dir) v3Zero up
            camLs = mat4MulVec4 viewBase (Vec4 camWorldPos.v3x camWorldPos.v3y camWorldPos.v3z 0.0)
            snappedX = fromIntegral (floor (camLs.v4x / texelSize) :: Int) * texelSize
            snappedY = fromIntegral (floor (camLs.v4y / texelSize) :: Int) * texelSize
            shiftX = snappedX - camLs.v4x
            shiftY = snappedY - camLs.v4y
            proj =
              orthographicLhReverseZVk
                (-radius + shiftX)
                (radius + shiftX)
                (-radius + shiftY)
                (radius + shiftY)
                0.1
                (radius * 3.5)
         in (radius, mat4Mul proj viewBase, texelSize)
      results = map buildOne [0 .. 3 :: Int]
   in TexelSnappedCsmCascades
        { tsccSplitDepthsM = [r | (r, _, _) <- results]
        , tsccCascadeMatrices = [m | (_, m, _) <- results]
        , tsccWorldTexelSizes = [t | (_, _, t) <- results]
        }

data DpsmShadowAtlasLayout = DpsmShadowAtlasLayout
  { dpsmAtlasSize :: !Word32
  , dpsmTileSize :: !Word32
  , dpsmMaxLights :: !Word32
  }
  deriving stock (Eq, Show, Generic)

newDpsmAtlasLayout :: Word32 -> Word32 -> DpsmShadowAtlasLayout
newDpsmAtlasLayout atlasSize tileSize =
  let tile = min (max 64 atlasSize) (max 64 tileSize)
      cols = max 1 (atlasSize `div` tile)
      rows = max 1 (atlasSize `div` tile)
      maxLights = (cols * rows) `div` 2
   in DpsmShadowAtlasLayout atlasSize tile maxLights

dpsmTileUvRect :: DpsmShadowAtlasLayout -> Word32 -> Bool -> Maybe (Float, Float, Float, Float)
dpsmTileUvRect layout lightIdx backHemi
  | lightIdx >= layout.dpsmMaxLights = Nothing
  | otherwise =
      let cols = max 1 (layout.dpsmAtlasSize `div` layout.dpsmTileSize)
          slot = lightIdx * 2 + (if backHemi then 1 else 0)
          col = slot `mod` cols
          row = slot `div` cols
          inv = fromIntegral layout.dpsmTileSize / fromIntegral layout.dpsmAtlasSize
       in Just (fromIntegral col * inv, fromIntegral row * inv, inv, inv)
