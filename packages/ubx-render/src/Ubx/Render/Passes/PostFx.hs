-- | Pure Phase 7-E modular Post-FX configurations, 8-preset `32^3` RGBA16F Color Grading
-- LUT generator, declarative feature compiler, and Laplacian sharpness metric (`IO 0%`).
module Ubx.Render.Passes.PostFx
  ( ColorGradeLutPreset (..)
  , allColorGradeLutPresets
  , lutPresetDisplayName
  , nextLutPreset
  , parseLutPreset
  , buildColorGradeLut32Rgba16f
  , Phase7eFeatureId (..)
  , TaauRcasConfig (..)
  , defaultTaauRcasConfig
  , MotionBlurConfig (..)
  , defaultMotionBlurConfig
  , BokehDofConfig (..)
  , defaultBokehDofConfig
  , BloomGodRaysConfig (..)
  , defaultBloomGodRaysConfig
  , TonemapGradeConfig (..)
  , defaultTonemapGradeConfig
  , StylizedOutlineConfig (..)
  , defaultStylizedOutlineConfig
  , Retro16BitConfig (..)
  , defaultRetro16BitConfig
  , TokusatsuFilmConfig (..)
  , defaultTokusatsuFilmConfig
  , PostFxChainConfig (..)
  , defaultPostFxChainConfig
  , compilePhase7eFeatures
  , meanLaplacianSharpness
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (toLower)
import Data.Text (Text)
import Data.Vector.Storable qualified as VS
import Data.Word (Word16, Word32, Word8)
import GHC.Float (castFloatToWord32)
import GHC.Generics (Generic)

data ColorGradeLutPreset
  = LutNeutral
  | LutWarmCinematic
  | LutCoolNoir
  | LutVibrant
  | LutWarmGolden
  | LutCoolCrisp
  | LutFilmic
  | LutPastel
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ColorGradeLutPreset
instance FromJSON ColorGradeLutPreset

allColorGradeLutPresets :: [ColorGradeLutPreset]
allColorGradeLutPresets = [minBound .. maxBound]

lutPresetDisplayName :: ColorGradeLutPreset -> Text
lutPresetDisplayName LutNeutral = "Off / Neutral"
lutPresetDisplayName LutWarmCinematic = "Warm Cinematic"
lutPresetDisplayName LutCoolNoir = "Cool Noir"
lutPresetDisplayName LutVibrant = "Stylized Vibrant"
lutPresetDisplayName LutWarmGolden = "Warm Golden"
lutPresetDisplayName LutCoolCrisp = "Cool Crisp"
lutPresetDisplayName LutFilmic = "Filmic"
lutPresetDisplayName LutPastel = "Soft Pastel"

nextLutPreset :: ColorGradeLutPreset -> ColorGradeLutPreset
nextLutPreset p
  | p == maxBound = minBound
  | otherwise = succ p

parseLutPreset :: String -> Maybe ColorGradeLutPreset
parseLutPreset raw =
  case map norm raw of
    "neutral" -> Just LutNeutral
    "none" -> Just LutNeutral
    "off" -> Just LutNeutral
    "vibrant" -> Just LutVibrant
    "warm_golden" -> Just LutWarmGolden
    "golden" -> Just LutWarmGolden
    "cool_crisp" -> Just LutCoolCrisp
    "cool" -> Just LutCoolCrisp
    "filmic" -> Just LutFilmic
    "pastel" -> Just LutPastel
    "warm_cinematic" -> Just LutWarmCinematic
    "cool_noir" -> Just LutCoolNoir
    _ -> Nothing
 where
  norm '-' = '_'
  norm c = toLower c

clamp01 :: Float -> Float
clamp01 x = max 0.0 (min 1.0 x)

f32ToF16Pure :: Float -> Word16
f32ToF16Pure x =
  let bits = castFloatToWord32 x
      sign = fromIntegral ((bits `shiftR` 16) .&. 0x8000) :: Word16
      exp32 = fromIntegral ((bits `shiftR` 23) .&. 0xFF) :: Int
      mant = bits .&. 0x007FFFFF
      exp16 = exp32 - 127 + 15
   in if exp32 == 0xFF
        then sign .|. 0x7C00 .|. (if mant /= 0 then 1 else 0)
        else
          if exp16 >= 31
            then sign .|. 0x7BFF
            else
              if exp16 <= 0
                then sign
                else sign .|. (fromIntegral exp16 `shiftL` 10) .|. fromIntegral (mant `shiftR` 13)

-- | Generates a `32^3` `RGBA16F` 3D color-grading LUT (matching Rust `tonemap_grade.rs`).
buildColorGradeLut32Rgba16f :: ColorGradeLutPreset -> [Word16]
buildColorGradeLut32Rgba16f preset =
  [ ch
  | b <- [0 .. n - 1]
  , g <- [0 .. n - 1]
  , r <- [0 .. n - 1]
  , let (rf, gf, bf) = applyPreset (fromIntegral r / nf) (fromIntegral g / nf) (fromIntegral b / nf)
  , ch <-
      [f32ToF16Pure (clamp01 rf), f32ToF16Pure (clamp01 gf), f32ToF16Pure (clamp01 bf), f32ToF16Pure 1.0]
  ]
 where
  n = 32 :: Int
  nf = 31.0 :: Float
  applyPreset r g b = case preset of
    LutNeutral -> (r, g, b)
    LutWarmCinematic ->
      ( min 1.0 (r * 1.12) ** 1.18
      , min 1.0 (g * 0.90) ** 1.42
      , min 1.0 (b * 0.56) ** 1.75
      )
    LutCoolNoir ->
      let luma = r * 0.2126 + g * 0.7152 + b * 0.0722
       in ( luma * 0.55 + r * 0.35
          , luma * 0.55 + g * 0.42
          , min 1.0 (luma * 0.55 + b * 0.58 + 0.06)
          )
    LutVibrant ->
      let luma = r * 0.2126 + g * 0.7152 + b * 0.0722
       in ( clamp01 (luma + (r - luma) * 1.24)
          , clamp01 (luma + (g - luma) * 1.20)
          , clamp01 (luma + (b - luma) * 1.22)
          )
    LutWarmGolden ->
      ( clamp01 (r * 1.08 + 0.02) ** 0.96
      , clamp01 (g * 1.01 + 0.01) ** 1.02
      , clamp01 (b * 0.88) ** 1.12
      )
    LutCoolCrisp ->
      ( clamp01 (r * 0.94) ** 1.04
      , clamp01 (g * 1.02)
      , clamp01 (b * 1.10 + 0.02) ** 0.96
      )
    LutFilmic ->
      let scurve x = x * x * (3.0 - 2.0 * x)
       in ( (r * 0.65 + scurve r * 0.35) * 0.96 + 0.02
          , (g * 0.65 + scurve g * 0.35) * 0.95 + 0.02
          , (b * 0.65 + scurve b * 0.35) * 0.92 + 0.04
          )
    LutPastel ->
      let luma = r * 0.2126 + g * 0.7152 + b * 0.0722
       in ( (luma * 0.22 + r * 0.78) * 0.88 + 0.08
          , (luma * 0.22 + g * 0.78) * 0.88 + 0.08
          , (luma * 0.22 + b * 0.78) * 0.88 + 0.09
          )

data Phase7eFeatureId
  = P7eTaauRcas
  | P7eMotionBlur
  | P7eBokehDof
  | P7eBloomGodRays
  | P7eTonemapGrade
  | P7eStylizedOutline
  | P7eRetro16Bit
  | P7eTokusatsuFilm
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Phase7eFeatureId
instance FromJSON Phase7eFeatureId

data TaauRcasConfig = TaauRcasConfig
  { trcEnabled :: !Bool
  , trcRcasEnabled :: !Bool
  , trcHistoryWeight :: !Float
  , trcRcasSharpness :: !Float
  , trcResetHistory :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultTaauRcasConfig :: TaauRcasConfig
defaultTaauRcasConfig = TaauRcasConfig True True 0.78 0.65 False

data MotionBlurConfig = MotionBlurConfig
  { mbcEnabled :: !Bool
  , mbcStrength :: !Float
  , mbcMaxRadiusUv :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultMotionBlurConfig :: MotionBlurConfig
defaultMotionBlurConfig = MotionBlurConfig False 1.0 0.045

data BokehDofConfig = BokehDofConfig
  { bdcEnabled :: !Bool
  , bdcFocusDepthRevZ :: !Float
  , bdcCocScale :: !Float
  , bdcMaxRadiusPx :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultBokehDofConfig :: BokehDofConfig
defaultBokehDofConfig = BokehDofConfig False 0.0 32.0 4.5

data BloomGodRaysConfig = BloomGodRaysConfig
  { bgrBloomEnabled :: !Bool
  , bgrBloomThreshold :: !Float
  , bgrBloomIntensity :: !Float
  , bgrGodRaysEnabled :: !Bool
  , bgrGodRaysIntensity :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultBloomGodRaysConfig :: BloomGodRaysConfig
defaultBloomGodRaysConfig = BloomGodRaysConfig False 0.32 0.95 False 0.52

data TonemapGradeConfig = TonemapGradeConfig
  { tgcUseAces :: !Bool
  , tgcUseAutoExposure :: !Bool
  , tgcManualExposure :: !Float
  , tgcLutPreset :: !ColorGradeLutPreset
  , tgcLutStrength :: !Float
  , tgcVignetteStrength :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultTonemapGradeConfig :: TonemapGradeConfig
defaultTonemapGradeConfig = TonemapGradeConfig False False 1.05 LutNeutral 0.0 0.28

data StylizedOutlineConfig = StylizedOutlineConfig
  { socEnabled :: !Bool
  , socDepthThreshold :: !Float
  , socNormalThreshold :: !Float
  , socInkStrength :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultStylizedOutlineConfig :: StylizedOutlineConfig
defaultStylizedOutlineConfig = StylizedOutlineConfig False 0.015 0.45 0.92

data Retro16BitConfig = Retro16BitConfig
  { rbcEnabled :: !Bool
  , rbcPixelScale :: !Float
  , rbcDitherStrength :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultRetro16BitConfig :: Retro16BitConfig
defaultRetro16BitConfig = Retro16BitConfig False 4.0 1.0

data TokusatsuFilmConfig = TokusatsuFilmConfig
  { tfcEnabled :: !Bool
  , tfcReduceFlash :: !Bool
  , tfcExposureScale :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultTokusatsuFilmConfig :: TokusatsuFilmConfig
defaultTokusatsuFilmConfig = TokusatsuFilmConfig False False 1.02

data PostFxChainConfig = PostFxChainConfig
  { pfxTaauRcas :: !TaauRcasConfig
  , pfxMotionBlur :: !MotionBlurConfig
  , pfxBokehDof :: !BokehDofConfig
  , pfxBloomRays :: !BloomGodRaysConfig
  , pfxTonemap :: !TonemapGradeConfig
  , pfxOutline :: !StylizedOutlineConfig
  , pfxRetro :: !Retro16BitConfig
  , pfxFilm :: !TokusatsuFilmConfig
  }
  deriving stock (Eq, Show, Generic)

defaultPostFxChainConfig :: PostFxChainConfig
defaultPostFxChainConfig =
  PostFxChainConfig
    defaultTaauRcasConfig
    defaultMotionBlurConfig
    defaultBokehDofConfig
    defaultBloomGodRaysConfig
    defaultTonemapGradeConfig
    defaultStylizedOutlineConfig
    defaultRetro16BitConfig
    defaultTokusatsuFilmConfig

-- | Returns active Phase 7-E Post-FX features in deterministic execution order.
compilePhase7eFeatures :: PostFxChainConfig -> [Phase7eFeatureId]
compilePhase7eFeatures cfg =
  [P7eTaauRcas | cfg.pfxTaauRcas.trcEnabled]
    <> [P7eBokehDof | cfg.pfxBokehDof.bdcEnabled]
    <> [P7eBloomGodRays | cfg.pfxBloomRays.bgrBloomEnabled || cfg.pfxBloomRays.bgrGodRaysEnabled]
    <> [P7eMotionBlur | cfg.pfxMotionBlur.mbcEnabled]
    <> [P7eTonemapGrade]
    <> [P7eStylizedOutline | cfg.pfxOutline.socEnabled]
    <> [P7eRetro16Bit | cfg.pfxRetro.rbcEnabled]
    <> [P7eTokusatsuFilm | cfg.pfxFilm.tfcEnabled]

-- | Mean absolute discrete Laplacian sharpness on Rec.709 luminance (strict tail recursion).
meanLaplacianSharpness :: Word32 -> Word32 -> VS.Vector Word8 -> Double
meanLaplacianSharpness w0 h0 rgba
  | w < 3 || h < 3 || VS.length rgba < w * h * 4 = 0.0
  | otherwise = goY 1 0.0 (0 :: Int)
 where
  w = fromIntegral w0 :: Int
  h = fromIntegral h0 :: Int
  lum x y =
    let i = (y * w + x) * 4
        r = fromIntegral (rgba VS.! i) :: Double
        g = fromIntegral (rgba VS.! (i + 1)) :: Double
        b = fromIntegral (rgba VS.! (i + 2)) :: Double
     in r * 0.2126 + g * 0.7152 + b * 0.0722
  goY y !acc !cnt
    | y >= h - 1 = acc / fromIntegral (max 1 cnt)
    | otherwise = goX y 1 acc cnt
  goX y x !acc !cnt
    | x >= w - 1 = goY (y + 1) acc cnt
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
