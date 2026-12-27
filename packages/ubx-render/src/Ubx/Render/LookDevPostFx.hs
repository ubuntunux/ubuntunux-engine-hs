-- | Deterministic Tokusatsu 35mm Film Look vs Clean 3D Miniature PostFX toggle
-- + true luminance SSIM comparator (`Ubx.Render.LookDevPostFx`).
module Ubx.Render.LookDevPostFx
  ( LookDevMode (..)
  , LookDevPostFxSettings (..)
  , defaultTokusatsuFilmSettings
  , defaultClean3dSettings
  , applyLookDevPostFx
  , computeSsimRgba
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Bits (shiftR, xor)
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)

data LookDevMode
  = ModeTokusatsuFilm
  | ModeClean3dMiniature
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON LookDevMode
instance FromJSON LookDevMode
instance HasJsonSchema LookDevMode

data LookDevPostFxSettings = LookDevPostFxSettings
  { ldMode :: !LookDevMode
  , ldHalogenTempK :: !Float
  , ldHalationStrength :: !Float
  , ldFilmGrainStrength :: !Float
  , ldTiltShiftBlur :: !Float
  , ldPhotosensitiveFlashClamp :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LookDevPostFxSettings
instance FromJSON LookDevPostFxSettings
instance HasJsonSchema LookDevPostFxSettings

defaultTokusatsuFilmSettings :: LookDevPostFxSettings
defaultTokusatsuFilmSettings =
  LookDevPostFxSettings
    { ldMode = ModeTokusatsuFilm
    , ldHalogenTempK = 4000.0
    , ldHalationStrength = 0.22
    , ldFilmGrainStrength = 0.045
    , ldTiltShiftBlur = 0.35
    , ldPhotosensitiveFlashClamp = True
    }

defaultClean3dSettings :: LookDevPostFxSettings
defaultClean3dSettings =
  LookDevPostFxSettings
    { ldMode = ModeClean3dMiniature
    , ldHalogenTempK = 6500.0
    , ldHalationStrength = 0.0
    , ldFilmGrainStrength = 0.0
    , ldTiltShiftBlur = 0.0
    , ldPhotosensitiveFlashClamp = True
    }

clampByte :: Float -> Word8
clampByte x = round (max 0.0 (min 255.0 x))

-- | Deterministic 35mm film grain via Wang 32-bit avalanche hash in `[-1, 1]` (no diagonal striping).
filmGrainAt :: Int -> Int -> Float
filmGrainAt x y =
  let s0 = (fromIntegral x * 374761393 + fromIntegral y * 668265263) :: Word32
      s1 = (s0 `xor` (s0 `shiftR` 13)) * 1274126177
      s2 = s1 `xor` (s1 `shiftR` 16)
   in (fromIntegral (s2 `mod` 10007) / 5003.5) - 1.0

applyLookDevPostFx ::
  LookDevPostFxSettings -> Word32 -> Word32 -> VS.Vector Word8 -> VS.Vector Word8
applyLookDevPostFx cfg w h pixels
  | cfg.ldMode == ModeClean3dMiniature = pixels
  | otherwise =
      let wi = fromIntegral w :: Int
          hi = fromIntegral h :: Int
          maxPeak = if cfg.ldPhotosensitiveFlashClamp then 235.0 else 255.0
          warmBias = max 0.0 (min 1.0 ((6500.0 - cfg.ldHalogenTempK) / 3000.0))
          rGain = 1.0 + 0.14 * warmBias
          gGain = 1.0 + 0.04 * warmBias
          bGain = 1.0 - 0.12 * warmBias
       in VS.generate (VS.length pixels) $ \i ->
            let pIdx = i `div` 4
                ch = i `mod` 4
                x = pIdx `mod` max 1 wi
                y = pIdx `div` max 1 wi
                base = fromIntegral (pixels VS.! i) :: Float
             in if ch == 3
                  then pixels VS.! i
                  else
                    let nx = (fromIntegral x / max 1.0 (fromIntegral wi)) - 0.5
                        ny = (fromIntegral y / max 1.0 (fromIntegral hi)) - 0.5
                        vig = 1.0 - cfg.ldTiltShiftBlur * min 0.45 (nx * nx * 0.9 + ny * ny * 1.4)
                        gain = case ch of
                          0 -> rGain
                          1 -> gGain
                          _ -> bGain
                        halo =
                          if base > 170.0
                            then (base - 170.0) * cfg.ldHalationStrength * (if ch == 0 then 1.35 else 0.7)
                            else 0.0
                        grain = filmGrainAt x y * cfg.ldFilmGrainStrength * 255.0
                        out = min maxPeak ((base * gain + halo) * vig + grain)
                     in clampByte out

-- | Global luminance SSIM between two equal-sized RGBA8 buffers (`1.0000` for identical images).
computeSsimRgba :: Word32 -> Word32 -> VS.Vector Word8 -> VS.Vector Word8 -> Double
computeSsimRgba w h imgA imgB
  | VS.length imgA /= VS.length imgB || w == 0 || h == 0 = 0.0
  | otherwise =
      let n = fromIntegral w * fromIntegral h :: Int
          lumaAt vec p =
            let o = p * 4
                r = fromIntegral (vec VS.! o) :: Double
                g = fromIntegral (vec VS.! (o + 1)) :: Double
                b = fromIntegral (vec VS.! (o + 2)) :: Double
             in 0.299 * r + 0.587 * g + 0.114 * b
          sumAB =
            foldl'
              ( \(sx, sy) p ->
                  let x = lumaAt imgA p
                      y = lumaAt imgB p
                   in (sx + x, sy + y)
              )
              (0.0, 0.0)
              [0 .. n - 1]
          nd = fromIntegral n
          muX = fst sumAB / nd
          muY = snd sumAB / nd
          (varX, varY, covXY) =
            foldl'
              ( \(vx, vy, cv) p ->
                  let dx = lumaAt imgA p - muX
                      dy = lumaAt imgB p - muY
                   in (vx + dx * dx, vy + dy * dy, cv + dx * dy)
              )
              (0.0, 0.0, 0.0)
              [0 .. n - 1]
          denom = max 1.0 (nd - 1.0)
          vx' = varX / denom
          vy' = varY / denom
          cv' = covXY / denom
          c1 = (0.01 * 255.0) ** 2
          c2 = (0.03 * 255.0) ** 2
          num = (2.0 * muX * muY + c1) * (2.0 * cv' + c2)
          den = (muX * muX + muY * muY + c1) * (vx' + vy' + c2)
       in if den <= 0 then 1.0 else max 0.0 (min 1.0 (num / den))
