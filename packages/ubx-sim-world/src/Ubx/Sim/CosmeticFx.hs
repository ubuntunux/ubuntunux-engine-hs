-- | Isolated `.fx` v2-driven `CosmeticFxWorld` (`ADR-008`, `Phase 9-B`).
-- Strictly separated from `SimWorld`'s `worldStateHash` and `swRng` so toggling VFX
-- emitters, particle bursts, or weapon ribbon trails never perturbs deterministic gameplay state.
module Ubx.Sim.CosmeticFx
  ( FxEmitterSpec (..)
  , defaultFxEmitterSpec
  , FxAssetFile (..)
  , parseFxAssetJson
  , CosmeticParticleSeed (..)
  , ActiveFxEmitter (..)
  , RibbonSample (..)
  , WeaponRibbonTrail (..)
  , CosmeticFxWorld (..)
  , newCosmeticFxWorld
  , setCosmeticFxEnabled
  , registerFxSpec
  , registerFxAsset
  , lookupFxSpec
  , spawnFxEmitter
  , spawnFxBurst
  , pushRibbonSample
  , stepCosmeticFx
  , drainParticleSpawns
  , fxRibbonTrails
  , activeFxEmitterCount
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON, eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( SeededRng
  , Vec3 (..)
  , Vec4 (..)
  , mkRng
  , nextRangeFloat
  , safeNormalize
  , v3Add
  , v3Cross
  , v3Length
  , v3Scale
  )

data FxEmitterSpec = FxEmitterSpec
  { fxesId :: !Text
  , fxesSpawnRate :: !Float
  , fxesBurstCount :: !Int
  , fxesLifetimeSec :: !Float
  , fxesInitialSpeed :: !Float
  , fxesSpreadRad :: !Float
  , fxesGravityScale :: !Float
  , fxesSizeStartM :: !Float
  , fxesSizeEndM :: !Float
  , fxesColorStart :: !Vec4
  , fxesColorEnd :: !Vec4
  , fxesEmissiveIntensity :: !Float
  , fxesAudioBankId :: !(Maybe Text)
  , fxesAdditive :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FxEmitterSpec

vec4FromList :: Vec4 -> [Float] -> Vec4
vec4FromList _ [r, g, b, a] = Vec4 r g b a
vec4FromList fallback _ = fallback

instance FromJSON FxEmitterSpec where
  parseJSON = withObject "FxEmitterSpec" $ \o -> do
    fid <- o .:? "fx_id" .!= ""
    rate <- (o .:? "spawn_rate" >>= \a -> maybe (o .:? "rate_per_sec") (pure . Just) a) .!= 0.0
    burst <- o .:? "burst_count" .!= 16
    life <- o .:? "lifetime_sec" .!= 0.65
    speed <-
      (o .:? "initial_speed" >>= \a -> maybe (o .:? "initial_speed_mps") (pure . Just) a) .!= 3.5
    spread <- o .:? "spread_rad" .!= 0.9
    grav <- o .:? "gravity_scale" .!= 0.6
    sz0 <- o .:? "size_start_m" .!= 0.18
    sz1 <- o .:? "size_end_m" .!= 0.04
    c0 <-
      maybe (Vec4 1.0 0.85 0.35 1.0) (vec4FromList (Vec4 1.0 0.85 0.35 1.0)) <$> o .:? "color_start_rgba"
    c1 <-
      maybe (Vec4 1.0 0.25 0.05 0.0) (vec4FromList (Vec4 1.0 0.25 0.05 0.0)) <$> o .:? "color_end_rgba"
    em <- o .:? "emissive_intensity" .!= 1.0
    audA <- o .:? "audio_bank_id"
    audB <- o .:? "audio_bank_ref"
    addB <- o .:? "additive" .!= True
    pure
      FxEmitterSpec
        { fxesId = fid
        , fxesSpawnRate = rate
        , fxesBurstCount = max 0 burst
        , fxesLifetimeSec = life
        , fxesInitialSpeed = speed
        , fxesSpreadRad = spread
        , fxesGravityScale = grav
        , fxesSizeStartM = sz0
        , fxesSizeEndM = sz1
        , fxesColorStart = c0
        , fxesColorEnd = c1
        , fxesEmissiveIntensity = em
        , fxesAudioBankId = audA <|> audB
        , fxesAdditive = addB
        }

defaultFxEmitterSpec :: FxEmitterSpec
defaultFxEmitterSpec =
  FxEmitterSpec
    { fxesId = "default_spark"
    , fxesSpawnRate = 0.0
    , fxesBurstCount = 16
    , fxesLifetimeSec = 0.65
    , fxesInitialSpeed = 3.5
    , fxesSpreadRad = 0.9
    , fxesGravityScale = 0.6
    , fxesSizeStartM = 0.18
    , fxesSizeEndM = 0.04
    , fxesColorStart = Vec4 1.0 0.85 0.35 1.0
    , fxesColorEnd = Vec4 1.0 0.25 0.05 0.0
    , fxesEmissiveIntensity = 1.0
    , fxesAudioBankId = Nothing
    , fxesAdditive = True
    }

data FxAssetFile = FxAssetFile
  { fxafSchemaVersion :: !Word32
  , fxafFxId :: !Text
  , fxafEmitter :: !FxEmitterSpec
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FxAssetFile

instance FromJSON FxAssetFile where
  parseJSON = withObject "FxAssetFile" $ \o -> do
    ver <- o .:? "schema_version" .!= 2
    fid <- o .: "fx_id"
    em0 <- o .:? "emitter" .!= defaultFxEmitterSpec
    let em = if T.null em0.fxesId then em0 {fxesId = fid} else em0
    pure (FxAssetFile ver fid em)

parseFxAssetJson :: ByteString -> Either Text FxAssetFile
parseFxAssetJson bytes = case eitherDecodeStrict' @FxAssetFile bytes of
  Left err -> Left (T.pack err)
  Right asset -> Right asset

data CosmeticParticleSeed = CosmeticParticleSeed
  { cpsPosition :: !Vec3
  , cpsVelocity :: !Vec3
  , cpsLifetimeSec :: !Float
  , cpsSizeStart :: !Float
  , cpsSizeEnd :: !Float
  , cpsGravityScale :: !Float
  , cpsColorStart :: !Vec4
  , cpsColorEnd :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

data ActiveFxEmitter = ActiveFxEmitter
  { afeSpecId :: !Text
  , afePosition :: !Vec3
  , afeDirection :: !Vec3
  , afeRemainingSec :: !Float
  , afeSpawnAccumulator :: !Float
  }
  deriving stock (Eq, Show)

data RibbonSample = RibbonSample
  { rsBaseWorld :: !Vec3
  , rsTipWorld :: !Vec3
  , rsAgeSec :: !Float
  , rsMaxAgeSec :: !Float
  , rsColorRgba :: !Vec4
  }
  deriving stock (Eq, Show)

data WeaponRibbonTrail = WeaponRibbonTrail
  { wrtTrailId :: !Text
  , wrtMaxSamples :: !Int
  , wrtSamples :: ![RibbonSample]
  }
  deriving stock (Eq, Show)

data CosmeticFxWorld = CosmeticFxWorld
  { cfwEnabled :: !Bool
  , cfwRng :: !SeededRng
  , cfwSpecs :: !(Map Text FxEmitterSpec)
  , cfwEmitters :: ![ActiveFxEmitter]
  , cfwPendingSpawns :: ![CosmeticParticleSeed]
  , cfwRibbons :: !(Map Text WeaponRibbonTrail)
  }
  deriving stock (Eq, Show)

newCosmeticFxWorld :: Word32 -> CosmeticFxWorld
newCosmeticFxWorld seed =
  CosmeticFxWorld
    { cfwEnabled = True
    , cfwRng = mkRng (fromIntegral seed)
    , cfwSpecs = Map.empty
    , cfwEmitters = []
    , cfwPendingSpawns = []
    , cfwRibbons = Map.empty
    }

setCosmeticFxEnabled :: Bool -> CosmeticFxWorld -> CosmeticFxWorld
setCosmeticFxEnabled enabled w
  | enabled = w {cfwEnabled = True}
  | otherwise =
      w
        { cfwEnabled = False
        , cfwEmitters = []
        , cfwPendingSpawns = []
        , cfwRibbons = Map.empty
        }

registerFxSpec :: FxEmitterSpec -> CosmeticFxWorld -> CosmeticFxWorld
registerFxSpec spec0 w =
  let spec = if T.null spec0.fxesId then spec0 {fxesId = "unnamed_fx"} else spec0
   in w {cfwSpecs = Map.insert spec.fxesId spec w.cfwSpecs}

registerFxAsset :: FxAssetFile -> CosmeticFxWorld -> CosmeticFxWorld
registerFxAsset asset = registerFxSpec (asset.fxafEmitter {fxesId = asset.fxafFxId})

lookupFxSpec :: Text -> CosmeticFxWorld -> Maybe FxEmitterSpec
lookupFxSpec fxId w = Map.lookup fxId w.cfwSpecs

normalizeDirOrUp :: Vec3 -> Vec3
normalizeDirOrUp d = if v3Length d > 1.0e-4 then safeNormalize d else Vec3 0 1 0

spawnFxEmitter :: Text -> Vec3 -> Vec3 -> Float -> CosmeticFxWorld -> (Bool, CosmeticFxWorld)
spawnFxEmitter fxId pos dir durationSec w
  | not w.cfwEnabled || not (Map.member fxId w.cfwSpecs) = (False, w)
  | otherwise =
      let em =
            ActiveFxEmitter
              { afeSpecId = fxId
              , afePosition = pos
              , afeDirection = normalizeDirOrUp dir
              , afeRemainingSec = max 0.01 durationSec
              , afeSpawnAccumulator = 0.0
              }
       in (True, w {cfwEmitters = em : w.cfwEmitters})

makeParticleSeed :: FxEmitterSpec -> Vec3 -> Vec3 -> SeededRng -> (CosmeticParticleSeed, SeededRng)
makeParticleSeed spec origin dir r0 =
  let (az, r1) = nextRangeFloat 0.0 (2.0 * pi) r0
      (cone, r2) = nextRangeFloat 0.0 (max 0.01 spec.fxesSpreadRad) r1
      (spdScale, r3) = nextRangeFloat 0.55 1.35 r2
      (lifeScale, r4) = nextRangeFloat 0.7 1.25 r3
      Vec3 _ dy _ = dir
      upRef = if abs dy > 0.9 then Vec3 1 0 0 else Vec3 0 1 0
      tangent = safeNormalize (v3Cross dir upRef)
      bitangent = safeNormalize (v3Cross dir tangent)
      sc = sin cone
      cc = cos cone
      velDir =
        safeNormalize
          ( v3Add
              (v3Add (v3Scale (sc * cos az) tangent) (v3Scale cc dir))
              (v3Scale (sc * sin az) bitangent)
          )
      speed = spec.fxesInitialSpeed * spdScale
      life = max 0.05 (spec.fxesLifetimeSec * lifeScale)
      Vec4 r0c g0c b0c a0c = spec.fxesColorStart
      boost = max 0.1 spec.fxesEmissiveIntensity
      cStart = Vec4 (r0c * boost) (g0c * boost) (b0c * boost) a0c
   in ( CosmeticParticleSeed
          { cpsPosition = origin
          , cpsVelocity = v3Scale speed velDir
          , cpsLifetimeSec = life
          , cpsSizeStart = spec.fxesSizeStartM
          , cpsSizeEnd = spec.fxesSizeEndM
          , cpsGravityScale = spec.fxesGravityScale
          , cpsColorStart = cStart
          , cpsColorEnd = spec.fxesColorEnd
          }
      , r4
      )

spawnFxBurst :: Text -> Vec3 -> Vec3 -> CosmeticFxWorld -> (Int, CosmeticFxWorld)
spawnFxBurst fxId pos dir w
  | not w.cfwEnabled = (0, w)
  | otherwise = case Map.lookup fxId w.cfwSpecs of
      Nothing -> (0, w)
      Just spec ->
        let n = spec.fxesBurstCount
            d = normalizeDirOrUp dir
            go 0 r acc = (r, acc)
            go k r acc =
              let (s, r') = makeParticleSeed spec pos d r
               in go (k - 1) r' (s : acc)
            (rng', spawned) = go n w.cfwRng []
         in (n, w {cfwRng = rng', cfwPendingSpawns = w.cfwPendingSpawns <> reverse spawned})

pushRibbonSample :: Text -> Vec3 -> Vec3 -> Float -> Vec4 -> CosmeticFxWorld -> CosmeticFxWorld
pushRibbonSample trailId baseW tipW maxAge color w
  | not w.cfwEnabled = w
  | otherwise =
      let sample = RibbonSample baseW tipW 0.0 (max 0.05 maxAge) color
          trail0 = Map.findWithDefault (WeaponRibbonTrail trailId 32 []) trailId w.cfwRibbons
          nextSamples = trail0.wrtSamples <> [sample]
          trimmed = drop (max 0 (length nextSamples - trail0.wrtMaxSamples)) nextSamples
       in w {cfwRibbons = Map.insert trailId (trail0 {wrtSamples = trimmed}) w.cfwRibbons}

stepCosmeticFx :: Float -> CosmeticFxWorld -> CosmeticFxWorld
stepCosmeticFx dtRaw w
  | not w.cfwEnabled = w
  | otherwise =
      let dt = max 0.0 dtRaw
          stepEmitter (kept, rng, spawned) em =
            let remSec = em.afeRemainingSec - dt
                (acc1, rng1, s1) = case Map.lookup em.afeSpecId w.cfwSpecs of
                  Just spec
                    | spec.fxesSpawnRate > 0.0 ->
                        emitWhile spec em (em.afeSpawnAccumulator + spec.fxesSpawnRate * dt) rng []
                  _ -> (em.afeSpawnAccumulator, rng, [])
                kept' =
                  if remSec > 0.0
                    then em {afeRemainingSec = remSec, afeSpawnAccumulator = acc1} : kept
                    else kept
             in (kept', rng1, spawned <> s1)
          emitWhile spec em acc r out
            | acc < 1.0 = (acc, r, reverse out)
            | otherwise =
                let (s, r') = makeParticleSeed spec em.afePosition em.afeDirection r
                 in emitWhile spec em (acc - 1.0) r' (s : out)
          (keptEmitters, rng', newSpawns) = foldl' stepEmitter ([], w.cfwRng, []) w.cfwEmitters
          ageTrail t =
            let ss = [s {rsAgeSec = s.rsAgeSec + dt} | s <- t.wrtSamples, s.rsAgeSec + dt < s.rsMaxAgeSec]
             in if null ss then Nothing else Just (t {wrtSamples = ss})
          ribbons' = Map.mapMaybe ageTrail w.cfwRibbons
       in w
            { cfwRng = rng'
            , cfwEmitters = reverse keptEmitters
            , cfwPendingSpawns = w.cfwPendingSpawns <> newSpawns
            , cfwRibbons = ribbons'
            }

drainParticleSpawns :: CosmeticFxWorld -> ([CosmeticParticleSeed], CosmeticFxWorld)
drainParticleSpawns w = (w.cfwPendingSpawns, w {cfwPendingSpawns = []})

fxRibbonTrails :: CosmeticFxWorld -> Map Text WeaponRibbonTrail
fxRibbonTrails = (.cfwRibbons)

activeFxEmitterCount :: CosmeticFxWorld -> Int
activeFxEmitterCount = length . (.cfwEmitters)
