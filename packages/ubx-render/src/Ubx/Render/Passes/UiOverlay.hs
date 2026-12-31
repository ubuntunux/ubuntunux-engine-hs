-- | Pure Phase 7-F native `1.0x` UI/`Sprite2D` quad builder, HUD region Laplacian sharpness
-- metric, and `.hfield` -> `LoadedMeshData` terrain geometry converter (`IO 0%`).
module Ubx.Render.Passes.UiOverlay
  ( HudTextLabel (..)
  , UiOverlayConfig (..)
  , defaultUiOverlayConfig
  , buildUiOverlayQuads
  , regionLaplacianSharpness
  , buildHeightFieldMesh
  )
where

import Data.Text (Text)
import Data.Vector.Storable qualified as VS
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word32, Word8)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..), Vec3 (..), Vec4, safeNormalize)
import Ubx.Core.Schema (HeightField (..), Sprite2dDrawCmd (..), UiDrawCmd (..))
import Ubx.Render.MeshAssets (LoadedMeshData (..))
import Ubx.Render.Types (StaticVertex (..))
import Ubx.Render.Vk.FullGfxTypes (Sprite2dVertex (..))

data HudTextLabel = HudTextLabel
  { htlText :: !Text
  , htlX :: !Float
  , htlY :: !Float
  , htlColorRgba :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

data UiOverlayConfig = UiOverlayConfig
  { uocEnabled :: !Bool
  , uocDisplayWidth :: !Word32
  , uocDisplayHeight :: !Word32
  }
  deriving stock (Eq, Show, Generic)

defaultUiOverlayConfig :: Word32 -> Word32 -> UiOverlayConfig
defaultUiOverlayConfig = UiOverlayConfig True

snapPx :: Float -> Float
snapPx x = fromIntegral (round x :: Int)

pushQuad ::
  Word32 ->
  (Float, Float, Float, Float) ->
  (Float, Float, Float, Float) ->
  Vec4 ->
  Bool ->
  ([Sprite2dVertex], [Word32])
pushQuad base (x, y, w, h) (u0, v0, du, dv) col doSnap =
  let qx = if doSnap then snapPx x else x
      qy = if doSnap then snapPx y else y
      vs =
        [ Sprite2dVertex (Vec3 qx qy 0.0) (Vec2 u0 v0) col
        , Sprite2dVertex (Vec3 (qx + w) qy 0.0) (Vec2 (u0 + du) v0) col
        , Sprite2dVertex (Vec3 (qx + w) (qy + h) 0.0) (Vec2 (u0 + du) (v0 + dv)) col
        , Sprite2dVertex (Vec3 qx (qy + h) 0.0) (Vec2 u0 (v0 + dv)) col
        ]
      is = [base, base + 1, base + 2, base, base + 2, base + 3]
   in (vs, is)

-- | Builds a single indexed `Sprite2dVertex` batch for `1.0x` display-space UI & sprites.
buildUiOverlayQuads :: [UiDrawCmd] -> [Sprite2dDrawCmd] -> ([Sprite2dVertex], [Word32])
buildUiOverlayQuads uiCmds sprites =
  let uiQuads = [(c.udcRectXywh, c.udcUvRect, c.udcColorRgba, True) | c <- uiCmds]
      spQuads =
        [ ((px, py, sx, sy), sp.sdcUvRect, sp.sdcColorRgba, sp.sdcPixelSnap)
        | sp <- sprites
        , let (px, py) = sp.sdcPosXy
        , let (sx, sy) = sp.sdcSizeXy
        ]
      allQ = uiQuads <> spQuads
      build (base, vAcc, iAcc) (rect, uv, col, snp) =
        let (vs, is) = pushQuad base rect uv col snp
         in (base + 4, vAcc <> vs, iAcc <> is)
      (_, outV, outI) = foldl' build (0, [], []) allQ
   in (outV, outI)

-- | Mean absolute discrete Laplacian sharpness on a clamped sub-rectangle (`[rx..rx+rw)` x `[ry..ry+rh)`).
regionLaplacianSharpness ::
  Word32 ->
  Word32 ->
  VS.Vector Word8 ->
  Int ->
  Int ->
  Int ->
  Int ->
  Double
regionLaplacianSharpness w0 h0 rgba rx ry rw rh
  | w < 3 || h < 3 || VS.length rgba < w * h * 4 = 0.0
  | xEnd <= xStart || yEnd <= yStart = 0.0
  | otherwise = goY yStart 0.0 (0 :: Int)
 where
  w = fromIntegral w0 :: Int
  h = fromIntegral h0 :: Int
  xStart = max 1 rx
  yStart = max 1 ry
  xEnd = min (w - 1) (rx + max 0 rw)
  yEnd = min (h - 1) (ry + max 0 rh)
  lum x y =
    let i = (y * w + x) * 4
        r = fromIntegral (rgba VS.! i) :: Double
        g = fromIntegral (rgba VS.! (i + 1)) :: Double
        b = fromIntegral (rgba VS.! (i + 2)) :: Double
     in r * 0.2126 + g * 0.7152 + b * 0.0722
  goY y !acc !cnt
    | y >= yEnd = acc / fromIntegral (max 1 cnt)
    | otherwise = goX y xStart acc cnt
  goX y x !acc !cnt
    | x >= xEnd = goY (y + 1) acc cnt
    | otherwise =
        let lap =
              abs
                ( 4.0 * lum x y
                    - lum (x - 1) y
                    - lum (x + 1) y
                    - lum x (y - 1)
                    - lum x (y + 1)
                )
         in goX y (x + 1) (acc + lap) (cnt + 1)

-- | Converts a `HeightField` (honoring `hfHoleMask`) into an indexed `LoadedMeshData` terrain mesh.
buildHeightFieldMesh :: HeightField -> LoadedMeshData
buildHeightFieldMesh hf
  | w < 2 || h < 2 = LoadedMeshData [] []
  | otherwise = LoadedMeshData verts indices
 where
  w = hf.hfWidth
  h = hf.hfHeight
  cs = hf.hfCellSizeM
  heightAt ix iz =
    let cx = max 0 (min (w - 1) ix)
        cz = max 0 (min (h - 1) iz)
        idx = cz * w + cx
     in if idx < VU.length hf.hfHeights then hf.hfHeights VU.! idx else 0.0
  isHole ix iz =
    let idx = iz * w + ix
     in idx < VU.length hf.hfHoleMask && (hf.hfHoleMask VU.! idx)
  verts =
    [ let x = hf.hfOriginX + fromIntegral ix * cs
          z = hf.hfOriginZ + fromIntegral iz * cs
          y = heightAt ix iz
          dhx = heightAt (ix + 1) iz - heightAt (ix - 1) iz
          dhz = heightAt ix (iz + 1) - heightAt ix (iz - 1)
          n = safeNormalize (Vec3 (-dhx) (2.0 * max 0.001 cs) (-dhz))
          u = fromIntegral ix / fromIntegral (max 1 (w - 1))
          v = fromIntegral iz / fromIntegral (max 1 (h - 1))
       in StaticVertex (Vec3 x y z) n (Vec2 u v)
    | iz <- [0 .. h - 1]
    , ix <- [0 .. w - 1]
    ]
  indices =
    [ fromIntegral vi
    | iz <- [0 .. h - 2]
    , ix <- [0 .. w - 2]
    , not (isHole ix iz || isHole (ix + 1) iz || isHole ix (iz + 1) || isHole (ix + 1) (iz + 1))
    , let i0 = iz * w + ix
          i1 = i0 + 1
          i2 = i0 + w
          i3 = i2 + 1
    , vi <- [i0, i2, i1, i1, i2, i3]
    ]
