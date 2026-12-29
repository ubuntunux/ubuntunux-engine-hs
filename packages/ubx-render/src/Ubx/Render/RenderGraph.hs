-- | Declarative 11-feature `RenderGraph`, automatic `Synchronization2` barrier derivation,
-- transient aliasing, `L1VramPool`, and Zero-Pop `SSE ±10%` LOD hysteresis (`ADR-008`..`ADR-010`).
module Ubx.Render.RenderGraph
  ( RenderFeature (..)
  , allRenderFeatures
  , RenderResourceId (..)
  , allRenderResources
  , renderResourceName
  , RenderPassNode (..)
  , CompiledBarrier (..)
  , CompiledRenderGraph (..)
  , compileRenderGraph
  , L1VramPool (..)
  , newL1VramPool
  , allocVramSlot
  , freeVramSlot
  , selectLodWithHysteresis
  , DualResolutionConfig (..)
  , mkDualResolutionConfig
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)

data RenderFeature
  = FeatureZPrepass
  | FeatureHiZ
  | FeatureShadow
  | FeatureMainPbr
  | FeatureSkinned
  | FeatureLandscape
  | FeatureOcean
  | FeatureVolumetrics
  | FeatureSprite2d
  | FeatureLookDevPostFx
  | FeatureUi
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON RenderFeature
instance FromJSON RenderFeature

allRenderFeatures :: [RenderFeature]
allRenderFeatures = [minBound .. maxBound]

data RenderResourceId
  = ResSceneDepth
  | ResHizMips
  | ResShadowAtlas
  | ResHdrColor
  | ResFogVol
  | ResLdrColor
  | ResPresentTarget
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON RenderResourceId
instance FromJSON RenderResourceId

allRenderResources :: [RenderResourceId]
allRenderResources = [minBound .. maxBound]

renderResourceName :: RenderResourceId -> Text
renderResourceName ResSceneDepth = "scene_depth"
renderResourceName ResHizMips = "hiz_mips"
renderResourceName ResShadowAtlas = "shadow_atlas"
renderResourceName ResHdrColor = "hdr_color"
renderResourceName ResFogVol = "fog_vol"
renderResourceName ResLdrColor = "ldr_color"
renderResourceName ResPresentTarget = "present_target"

data RenderPassNode = RenderPassNode
  { rpnFeature :: !RenderFeature
  , rpnName :: !Text
  , rpnReads :: ![RenderResourceId]
  , rpnWrites :: ![RenderResourceId]
  }
  deriving stock (Eq, Show, Generic)

data CompiledBarrier = CompiledBarrier
  { cbResource :: !RenderResourceId
  , cbFromPass :: !Text
  , cbToPass :: !Text
  }
  deriving stock (Eq, Show, Generic)

data CompiledRenderGraph = CompiledRenderGraph
  { crgActivePasses :: ![RenderPassNode]
  , crgCulledFeatures :: ![RenderFeature]
  , crgBarriers :: ![CompiledBarrier]
  , crgTransientAliases :: !Int
  }
  deriving stock (Eq, Show, Generic)

defaultPassTable :: [RenderPassNode]
defaultPassTable =
  [ RenderPassNode FeatureZPrepass "z_prepass" [] [ResSceneDepth]
  , RenderPassNode FeatureHiZ "hiz_pyramid" [ResSceneDepth] [ResHizMips]
  , RenderPassNode FeatureShadow "shadow_csm" [] [ResShadowAtlas]
  , RenderPassNode FeatureMainPbr "main_pbr" [ResSceneDepth, ResHizMips, ResShadowAtlas] [ResHdrColor]
  , RenderPassNode FeatureSkinned "skinned_pbr" [ResSceneDepth, ResShadowAtlas] [ResHdrColor]
  , RenderPassNode FeatureLandscape "landscape_cdlod" [ResSceneDepth, ResShadowAtlas] [ResHdrColor]
  , RenderPassNode FeatureOcean "fft_ocean" [ResSceneDepth] [ResHdrColor]
  , RenderPassNode FeatureVolumetrics "froxel_fog" [ResSceneDepth, ResShadowAtlas] [ResFogVol]
  , RenderPassNode FeatureSprite2d "sprite_flipbook" [ResSceneDepth] [ResHdrColor]
  , RenderPassNode
      FeatureLookDevPostFx
      "lookdev_postfx"
      [ResHdrColor, ResFogVol, ResSceneDepth]
      [ResLdrColor]
  , RenderPassNode FeatureUi "ui_overlay" [ResLdrColor] [ResPresentTarget]
  ]

-- | Compiles only enabled passes, derives write->read Synchronization2 barriers,
-- and computes transient aliasing opportunities.
compileRenderGraph :: Set RenderFeature -> CompiledRenderGraph
compileRenderGraph enabled =
  let active = [p | p <- defaultPassTable, Set.member p.rpnFeature enabled]
      culled = [f | f <- allRenderFeatures, not (Set.member f enabled)]
      go _ [] acc = reverse acc
      go lastWriter (p : ps) acc =
        let newBarriers =
              [ CompiledBarrier res wName p.rpnName
              | res <- p.rpnReads
              , Just wName <- [Map.lookup res lastWriter]
              ]
            nextWriter = foldl' (\m r -> Map.insert r p.rpnName m) lastWriter p.rpnWrites
         in go nextWriter ps (reverse newBarriers <> acc)
      barriers = go Map.empty active []
      aliases = countNonOverlappingAliases active
   in CompiledRenderGraph active culled barriers aliases
 where
  -- Real transient resource lifetime interval non-overlap analysis.
  countNonOverlappingAliases :: [RenderPassNode] -> Int
  countNonOverlappingAliases nodes =
    let indexed = zip [0 :: Int ..] nodes
        recordUse m (idx, p) =
          let touched = p.rpnReads <> p.rpnWrites
              upd mm r = Map.insertWith (\(a1, b1) (a2, b2) -> (min a1 a2, max b1 b2)) r (idx, idx) mm
           in foldl' upd m touched
        lifetimes = Map.toList (foldl' recordUse Map.empty indexed)
        transients = [iv | (r, iv) <- lifetimes, r /= ResPresentTarget]
        nonOverlap (s1, e1) (s2, e2) = e1 < s2 || e2 < s1
        pairs [] = 0
        pairs (x : xs) = length (filter (nonOverlap x) xs) + pairs xs
     in pairs transients

data L1VramPool = L1VramPool
  { l1BudgetBytes :: !Int
  , l1UsedBytes :: !Int
  , l1Slots :: !(Map Text Int)
  , l1MipTailPromotions :: !Int
  }
  deriving stock (Eq, Show, Generic)

newL1VramPool :: Int -> L1VramPool
newL1VramPool budget = L1VramPool budget 0 Map.empty 0

allocVramSlot :: Text -> Int -> Bool -> L1VramPool -> Either Text L1VramPool
allocVramSlot key bytes isMipTail pool
  | bytes < 0 = Left "negative VRAM allocation"
  | pool.l1UsedBytes + bytes > pool.l1BudgetBytes = Left "L1 VRAM pool budget exceeded"
  | otherwise =
      let old = Map.findWithDefault 0 key pool.l1Slots
       in Right
            pool
              { l1UsedBytes = pool.l1UsedBytes - old + bytes
              , l1Slots = Map.insert key bytes pool.l1Slots
              , l1MipTailPromotions = pool.l1MipTailPromotions + if isMipTail then 1 else 0
              }

freeVramSlot :: Text -> L1VramPool -> L1VramPool
freeVramSlot key pool =
  case Map.lookup key pool.l1Slots of
    Nothing -> pool
    Just sz -> pool {l1UsedBytes = max 0 (pool.l1UsedBytes - sz), l1Slots = Map.delete key pool.l1Slots}

-- | Zero-Pop LOD selector using `SSE ±10%` hysteresis bands (`ADR-010`).
selectLodWithHysteresis :: Int -> Float -> (Int, Float)
selectLodWithHysteresis currentLod screenSizePx =
  let thresholds = [220.0, 110.0, 50.0] -- LOD0->1, LOD1->2, LOD2->3
      hyst = 0.10
      down i = screenSizePx < (thresholds !! i) * (1.0 - hyst)
      up i = screenSizePx > (thresholds !! i) * (1.0 + hyst)
      nextLod
        | currentLod == 0 && down 0 = 1
        | currentLod == 1 && down 1 = 2
        | currentLod == 2 && down 2 = 3
        | currentLod == 3 && up 2 = 2
        | currentLod == 2 && up 1 = 1
        | currentLod == 1 && up 0 = 0
        | otherwise = currentLod
      stbnDither = if nextLod /= currentLod then 0.5 else 0.0
   in (nextLod, stbnDither)

-- | Dual-Resolution RenderGraph configuration (`Phase 7-A`): renders 3D passes at
-- `InternalRenderExtent` and upsamples/composites UI & AOV inspector at `DisplayOutputExtent`.
data DualResolutionConfig = DualResolutionConfig
  { drcDisplayWidth :: !Word32
  , drcDisplayHeight :: !Word32
  , drcRenderScale :: !Float
  , drcInternalWidth :: !Word32
  , drcInternalHeight :: !Word32
  , drcMipLodBias :: !Float
  }
  deriving stock (Eq, Show, Generic)

mkDualResolutionConfig :: Word32 -> Word32 -> Float -> DualResolutionConfig
mkDualResolutionConfig displayW displayH rawScale =
  let dw = max 1 displayW
      dh = max 1 displayH
      s = max 0.5 (min 1.0 rawScale)
      roundHalfUp x = max 1 (floor (x + 0.5))
      sD = realToFrac s :: Double
      iw = roundHalfUp (fromIntegral dw * sD)
      ih = roundHalfUp (fromIntegral dh * sD)
      bias = logBase 2 s
   in DualResolutionConfig dw dh s iw ih bias
