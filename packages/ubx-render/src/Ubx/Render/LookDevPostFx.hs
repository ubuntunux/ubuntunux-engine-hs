-- | Deterministic Tokusatsu 35mm Film Look vs Clean 3D Miniature PostFX toggle
-- + true luminance SSIM comparator (`Ubx.Render.LookDevPostFx`).
module Ubx.Render.LookDevPostFx
  ( LookDevMode (..)
  , LookDevPostFxSettings (..)
  , LookDevComputeParams (..)
  , defaultTokusatsuFilmSettings
  , defaultClean3dSettings
  , lookdevSettingsToComputeParams
  , applyLookDevPostFx
  , applyLookDevComputeCpuRef
  , computeSsimRgba
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Bits (shiftR, xor, (.&.))
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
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

-- | 48-byte push-constant payload matching `lookdev_postfx.comp` (`Phase 7-C`).
data LookDevComputeParams = LookDevComputeParams
  { lcpWidth :: !Word32
  , lcpHeight :: !Word32
  , lcpExposure :: !Float
  , lcpAutoExposureGain :: !Float
  , lcpFlags :: !Word32
  , lcpPixelScale :: !Word32
  , lcpEdgeOutline :: !Float
  , lcpFogStrength :: !Float
  , lcpDofStrength :: !Float
  , lcpSkyTintR :: !Float
  , lcpSkyTintG :: !Float
  , lcpSkyTintB :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance Storable LookDevComputeParams where
  sizeOf _ = 48
  alignment _ = 4
  peek ptr =
    LookDevComputeParams
      <$> peekElemOff (castPtr ptr) 0
      <*> peekElemOff (castPtr ptr) 1
      <*> peekElemOff (castPtr ptr) 2
      <*> peekElemOff (castPtr ptr) 3
      <*> peekElemOff (castPtr ptr) 4
      <*> peekElemOff (castPtr ptr) 5
      <*> peekElemOff (castPtr ptr) 6
      <*> peekElemOff (castPtr ptr) 7
      <*> peekElemOff (castPtr ptr) 8
      <*> peekElemOff (castPtr ptr) 9
      <*> peekElemOff (castPtr ptr) 10
      <*> peekElemOff (castPtr ptr) 11
  poke ptr p = do
    pokeElemOff (castPtr ptr) 0 p.lcpWidth
    pokeElemOff (castPtr ptr) 1 p.lcpHeight
    pokeElemOff (castPtr ptr) 2 p.lcpExposure
    pokeElemOff (castPtr ptr) 3 p.lcpAutoExposureGain
    pokeElemOff (castPtr ptr) 4 p.lcpFlags
    pokeElemOff (castPtr ptr) 5 p.lcpPixelScale
    pokeElemOff (castPtr ptr) 6 p.lcpEdgeOutline
    pokeElemOff (castPtr ptr) 7 p.lcpFogStrength
    pokeElemOff (castPtr ptr) 8 p.lcpDofStrength
    pokeElemOff (castPtr ptr) 9 p.lcpSkyTintR
    pokeElemOff (castPtr ptr) 10 p.lcpSkyTintG
    pokeElemOff (castPtr ptr) 11 p.lcpSkyTintB

lookdevSettingsToComputeParams :: Word32 -> Word32 -> LookDevPostFxSettings -> LookDevComputeParams
lookdevSettingsToComputeParams w h cfg =
  case cfg.ldMode of
    ModeClean3dMiniature ->
      LookDevComputeParams w h 1.0 1.0 0 1 0.0 0.0 0.0 0.45 0.56 0.68
    ModeTokusatsuFilm ->
      let warm = max 0.0 (min 1.0 ((6500.0 - cfg.ldHalogenTempK) / 3000.0))
          flags = 2 + 4 -- bit1: dof, bit2: fog
       in LookDevComputeParams
            w
            h
            (1.0 + cfg.ldHalationStrength * 0.25)
            1.0
            flags
            1
            0.0
            (0.18 + cfg.ldHalationStrength * 0.35)
            (min 0.5 cfg.ldTiltShiftBlur)
            (0.62 + warm * 0.22)
            (0.56 + warm * 0.08)
            (0.48 - warm * 0.14)

-- | Exact CPU reference matching `shaders/glsl/postfx/lookdev_postfx.comp` for honest GPU vs CPU SSIM parity.
applyLookDevComputeCpuRef :: LookDevComputeParams -> VS.Vector Word8 -> VS.Vector Word8
applyLookDevComputeCpuRef pc pixels =
  let wi = fromIntegral pc.lcpWidth :: Int
      hi = fromIntegral pc.lcpHeight :: Int
      dofOn = (pc.lcpFlags .&. 2) /= 0
      fogOn = (pc.lcpFlags .&. 4) /= 0
      clamp01 x = max 0.0 (min 1.0 x)
      loadC x y c =
        let cx = max 0 (min (wi - 1) x)
            cy = max 0 (min (hi - 1) y)
         in fromIntegral (pixels VS.! ((cy * wi + cx) * 4 + c)) / 255.0 :: Float
      aces x = clamp01 ((x * (2.51 * x + 0.03)) / (x * (2.43 * x + 0.59) + 0.14))
      gain = max (pc.lcpExposure * pc.lcpAutoExposureGain) 0.05
      invW = 1.0 / max 1.0 (fromIntegral wi)
      invH = 1.0 / max 1.0 (fromIntegral hi)
   in VS.generate (VS.length pixels) $ \i ->
        let pIdx = i `div` 4
            ch = i `mod` 4
            x = pIdx `mod` max 1 wi
            y = pIdx `div` max 1 wi
         in if ch == 3
              then 255
              else
                let base0 = loadC x y ch
                    base1 =
                      if dofOn && pc.lcpDofStrength > 0.001
                        then
                          let u = fromIntegral x * invW - 0.5
                              v = fromIntegral y * invH - 0.5
                              edgeDist = clamp01 (sqrt (u * u + v * v) * 1.85)
                              blurAmt = edgeDist * edgeDist * clamp01 pc.lcpDofStrength
                              blur =
                                0.25
                                  * ( loadC (x - 2) y ch
                                        + loadC (x + 2) y ch
                                        + loadC x (y - 2) ch
                                        + loadC x (y + 2) ch
                                    )
                           in base0 * (1.0 - blurAmt) + blur * blurAmt
                        else base0
                    base2 =
                      if fogOn && pc.lcpFogStrength > 0.001
                        then
                          let v = fromIntegral y * invH
                              horizon = exp (-(abs (v - 0.30) * 6.5))
                              skyTint = case ch of
                                0 -> pc.lcpSkyTintR
                                1 -> pc.lcpSkyTintG
                                _ -> pc.lcpSkyTintB
                              fAmt = clamp01 (horizon * pc.lcpFogStrength * 0.35)
                              fAmt' = min 0.28 fAmt
                           in base1 * (1.0 - fAmt') + skyTint * fAmt'
                        else base1
                    lin = (max 0.0 base2 ** 2.2) * gain
                    tm = aces (lin * 1.45)
                    srgb = max 0.0 tm ** (1.0 / 2.2)
                    vnx = fromIntegral x * invW * 2.0 - 1.0
                    vny = fromIntegral y * invH * 2.0 - 1.0
                    vig = 1.0 - min 0.32 (max 0.0 ((vnx * vnx + vny * vny) * 0.14))
                    out = clamp01 (srgb * vig)
                 in clampByte (out * 255.0)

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
