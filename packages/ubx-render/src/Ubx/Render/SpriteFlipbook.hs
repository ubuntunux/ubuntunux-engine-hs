-- | 12-15fps time-quantized black-powder explosion flipbook playback decoupled from 60fps gameplay.
module Ubx.Render.SpriteFlipbook
  ( FlipbookSpec (..)
  , defaultPyroFlipbook
  , quantizeFlipbookFrame
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec4 (..))

data FlipbookSpec = FlipbookSpec
  { fsTexturePath :: !Text
  , fsFps :: !Float
  , fsCols :: !Int
  , fsRows :: !Int
  , fsLoop :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FlipbookSpec
instance FromJSON FlipbookSpec

defaultPyroFlipbook :: FlipbookSpec
defaultPyroFlipbook =
  FlipbookSpec
    { fsTexturePath = "assets/textures/dino_lancer_v/pyro_explosion_flipbook_4x4.dds"
    , fsFps = 12.0
    , fsCols = 4
    , fsRows = 4
    , fsLoop = False
    }

-- | Returns `(quantizedFrameIndex, uvRect (u0, v0, u1, v1))` at 12-15fps cel rate.
quantizeFlipbookFrame :: Float -> FlipbookSpec -> (Int, Vec4)
quantizeFlipbookFrame elapsedSec spec =
  let cols = max 1 spec.fsCols
      rows = max 1 spec.fsRows
      total = cols * rows
      rawIdx = floor (max 0.0 elapsedSec * max 1.0 spec.fsFps) :: Int
      idx = if spec.fsLoop then rawIdx `mod` total else min (total - 1) rawIdx
      cx = idx `mod` cols
      cy = idx `div` cols
      du = 1.0 / fromIntegral cols
      dv = 1.0 / fromIntegral rows
   in ( idx
      , Vec4
          (fromIntegral cx * du)
          (fromIntegral cy * dv)
          (fromIntegral (cx + 1) * du)
          (fromIntegral (cy + 1) * dv)
      )
