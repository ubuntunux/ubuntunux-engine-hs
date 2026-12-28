-- | Safe, on-demand dirty-stamp `RenderFeature` (`Phase 7-B`, `ADR-008` / `ADR-009`).
-- Clean frames incur zero stamp pass work.
module Ubx.Render.Passes.DynamicSurface
  ( DynamicSurfaceStampRequest (..)
  , DynamicSurfaceStampFeature (..)
  , newDynamicSurfaceStamp
  , markStampDirty
  , isStampDirty
  , isStampFeatureEnabled
  , clearStampDirty
  )
where

import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)

data DynamicSurfaceStampRequest = DynamicSurfaceStampRequest
  { dssTargetId :: !Text
  , dssUvCenter :: !(Float, Float)
  , dssUvRadius :: !Float
  , dssColorRgba :: !(Float, Float, Float, Float)
  , dssRotationRad :: !Float
  }
  deriving stock (Eq, Show, Generic)

data DynamicSurfaceStampFeature = DynamicSurfaceStampFeature
  { dsfEnabled :: !Bool
  , dsfTargetSize :: !Word32
  , dsfPending :: ![DynamicSurfaceStampRequest]
  }
  deriving stock (Eq, Show, Generic)

newDynamicSurfaceStamp :: Word32 -> DynamicSurfaceStampFeature
newDynamicSurfaceStamp sz = DynamicSurfaceStampFeature False (max 64 sz) []

markStampDirty ::
  DynamicSurfaceStampRequest -> DynamicSurfaceStampFeature -> DynamicSurfaceStampFeature
markStampDirty req f = f {dsfEnabled = True, dsfPending = f.dsfPending <> [req]}

isStampDirty :: DynamicSurfaceStampFeature -> Bool
isStampDirty f = not (null f.dsfPending)

isStampFeatureEnabled :: DynamicSurfaceStampFeature -> Bool
isStampFeatureEnabled f = f.dsfEnabled && not (null f.dsfPending)

clearStampDirty :: DynamicSurfaceStampFeature -> (Int, DynamicSurfaceStampFeature)
clearStampDirty f = (length f.dsfPending, f {dsfEnabled = False, dsfPending = []})
