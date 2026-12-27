-- | Deterministic SplitMix64 PRNG (zero IO, zero global state).
module Ubx.Core.Math.Rng
  ( SeededRng (..)
  , mkRng
  , nextWord64
  , nextFloat01
  , nextRangeFloat
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Bits (shiftR, xor)
import Data.Word (Word64)
import GHC.Generics (Generic)

newtype SeededRng = SeededRng {rngState :: Word64}
  deriving stock (Eq, Show, Generic)
  deriving newtype (NFData, ToJSON, FromJSON)

mkRng :: Word64 -> SeededRng
mkRng = SeededRng

nextWord64 :: SeededRng -> (Word64, SeededRng)
nextWord64 (SeededRng s) =
  let s1 = s + 0x9E3779B97F4A7C15
      z0 = s1
      z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
      z3 = z2 `xor` (z2 `shiftR` 31)
   in (z3, SeededRng s1)

nextFloat01 :: SeededRng -> (Float, SeededRng)
nextFloat01 rng =
  let (w, rng') = nextWord64 rng
      f = fromIntegral (w `shiftR` 40) / 16777216.0
   in (f, rng')

nextRangeFloat :: Float -> Float -> SeededRng -> (Float, SeededRng)
nextRangeFloat lo hi rng =
  let (t, rng') = nextFloat01 rng
   in (lo + (hi - lo) * t, rng')
