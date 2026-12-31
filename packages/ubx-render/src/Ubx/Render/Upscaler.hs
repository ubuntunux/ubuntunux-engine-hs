-- | `RenderUpscaler` plugin boundary & `TAAU + RCAS` native temporal upscaler (`Phase 7-E`).
--
-- Defines the engine-side boundary for external `FSR 2/3`, `XeSS`, or `DLSS` adapters
-- while providing deterministic Halton (2, 3) sub-pixel jitter and `TaauRcasUpscaler`.
module Ubx.Render.Upscaler
  ( UpscalerBackendKind (..)
  , UpscalerFrameInputs (..)
  , RenderUpscaler (..)
  , halton23JitterNdc
  , TaauRcasUpscaler (..)
  , defaultTaauRcasUpscaler
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec2 (..))

data UpscalerBackendKind
  = NativeTaauRcas
  | Fsr23Adapter
  | XessAdapter
  | DlssAdapter
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON UpscalerBackendKind
instance FromJSON UpscalerBackendKind

data UpscalerFrameInputs = UpscalerFrameInputs
  { ufiInternalWidth :: !Word32
  , ufiInternalHeight :: !Word32
  , ufiDisplayWidth :: !Word32
  , ufiDisplayHeight :: !Word32
  , ufiJitterNdc :: !Vec2
  , ufiHistoryWeight :: !Float
  , ufiRcasSharpness :: !Float
  , ufiResetHistory :: !Bool
  }
  deriving stock (Eq, Show, Generic)

-- | Pluggable temporal upscaling contract (`NativeTaauRcas`, `FSR 2/3`, `XeSS`, `DLSS`).
class RenderUpscaler u where
  upscalerBackendKind :: u -> UpscalerBackendKind
  upscalerName :: u -> Text
  upscalerSupportsHdr :: u -> Bool
  upscalerSupportsHdr _ = True
  upscalerRecommendedJitter :: u -> Word32 -> Word32 -> Word32 -> Vec2
  upscalerRecommendedJitter _ = halton23JitterNdc
  upscalerPrepareFrame :: UpscalerFrameInputs -> u -> u

radicalInverse :: Word32 -> Word32 -> Float
radicalInverse idx0 base = go idx0 1.0 0.0
 where
  b = fromIntegral (max 2 base) :: Float
  go 0 _ r = r
  go i f r =
    let f' = f / b
        digit = fromIntegral (i `mod` base) :: Float
     in go (i `div` base) f' (r + f' * digit)

-- | Deterministic Halton (2, 3) sequence mapped to NDC jitter offset `[-0.5, +0.5] px`.
halton23JitterNdc :: Word32 -> Word32 -> Word32 -> Vec2
halton23JitterNdc frameIndex width height =
  let idx = (frameIndex `mod` 16) + 1
      hx = radicalInverse idx 2 - 0.5
      hy = radicalInverse idx 3 - 0.5
      w = fromIntegral (max 1 width) :: Float
      h = fromIntegral (max 1 height) :: Float
   in Vec2 ((hx * 2.0) / w) ((hy * 2.0) / h)

-- | Default built-in `TAAU + HDR-Safe AMD RCAS` temporal upscaler implementation.
data TaauRcasUpscaler = TaauRcasUpscaler
  { truLastInputs :: !(Maybe UpscalerFrameInputs)
  , truFramesPrepared :: !Word64
  }
  deriving stock (Eq, Show, Generic)

defaultTaauRcasUpscaler :: TaauRcasUpscaler
defaultTaauRcasUpscaler = TaauRcasUpscaler Nothing 0

instance RenderUpscaler TaauRcasUpscaler where
  upscalerBackendKind _ = NativeTaauRcas
  upscalerName _ = "native_taau_rcas"
  upscalerPrepareFrame inputs u =
    u
      { truLastInputs = Just inputs
      , truFramesPrepared = truFramesPrepared u + 1
      }
