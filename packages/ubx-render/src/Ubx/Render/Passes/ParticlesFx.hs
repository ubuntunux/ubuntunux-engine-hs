-- | Pure GPU particle seed conversion, weapon ribbon trail tessellation,
-- and RenderGraph registration (`Phase 9-B`, zero `ubx-sim-world` dependency).
module Ubx.Render.Passes.ParticlesFx
  ( ParticleSeedInput (..)
  , RibbonSampleInput (..)
  , RibbonTrailInput (..)
  , ParticlesFxConfig (..)
  , defaultParticlesFxConfig
  , buildInitialGpuParticles
  , buildRibbonTrailVertices
  , phase9bRenderGraphPasses
  , particlesFxFlipbookFrame
  )
where

import Data.Text (Text)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec3 (..), Vec4 (..), v3Sub)
import Ubx.Render.SpriteFlipbook (FlipbookSpec, defaultPyroFlipbook, quantizeFlipbookFrame)
import Ubx.Render.Vk.FullGfxTypes (FxVertex (..), GpuParticle (..))

data ParticleSeedInput = ParticleSeedInput
  { psiPosition :: !Vec3
  , psiVelocity :: !Vec3
  , psiLifetimeSec :: !Float
  , psiSizeStart :: !Float
  , psiSizeEnd :: !Float
  , psiGravityScale :: !Float
  , psiColorStart :: !Vec4
  , psiColorEnd :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

data RibbonSampleInput = RibbonSampleInput
  { rsiBaseWorld :: !Vec3
  , rsiTipWorld :: !Vec3
  , rsiAgeSec :: !Float
  , rsiMaxAgeSec :: !Float
  , rsiColorRgba :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

data RibbonTrailInput = RibbonTrailInput
  { rtiTrailId :: !Text
  , rtiSamples :: ![RibbonSampleInput]
  }
  deriving stock (Eq, Show, Generic)

data ParticlesFxConfig = ParticlesFxConfig
  { pfcEnabled :: !Bool
  , pfcGravityY :: !Float
  , pfcDrag :: !Float
  , pfcFlipbook :: !FlipbookSpec
  }
  deriving stock (Eq, Show)

defaultParticlesFxConfig :: ParticlesFxConfig
defaultParticlesFxConfig =
  ParticlesFxConfig
    { pfcEnabled = True
    , pfcGravityY = -1.8
    , pfcDrag = 0.25
    , pfcFlipbook = defaultPyroFlipbook
    }

-- | Converts world-space particle seeds into camera-relative `GpuParticle` structs.
buildInitialGpuParticles :: [ParticleSeedInput] -> Vec3 -> [GpuParticle]
buildInitialGpuParticles seeds camPos =
  [ let Vec3 px py pz = v3Sub s.psiPosition camPos
        Vec3 vx vy vz = s.psiVelocity
     in GpuParticle
          (Vec4 px py pz (max 0.05 s.psiLifetimeSec))
          (Vec4 vx vy vz 0.0)
          s.psiColorStart
          s.psiColorEnd
          (Vec4 s.psiSizeStart s.psiSizeEnd s.psiGravityScale 1.0)
  | s <- seeds
  ]

-- | Tessellates weapon ribbon trails into camera-relative triangle quads (`uv_mode.z = 1.0`).
buildRibbonTrailVertices :: [RibbonTrailInput] -> Vec3 -> [FxVertex]
buildRibbonTrailVertices trails camPos = concatMap tessellateTrail trails
 where
  tessellateTrail trail =
    let ss = trail.rtiSamples
        n = length ss
     in if n < 2
          then []
          else
            let denom = fromIntegral (n - 1) :: Float
                mkPair (i, (a, b)) =
                  let u0 = fromIntegral i / denom
                      u1 = fromIntegral (i + 1) / denom
                      fade0 = max 0.0 (min 1.0 (1.0 - a.rsiAgeSec / max 0.05 a.rsiMaxAgeSec))
                      fade1 = max 0.0 (min 1.0 (1.0 - b.rsiAgeSec / max 0.05 b.rsiMaxAgeSec))
                      Vec4 r0 g0 b0 al0 = a.rsiColorRgba
                      Vec4 r1 g1 b1 al1 = b.rsiColorRgba
                      c0 = Vec4 r0 g0 b0 (al0 * fade0)
                      c1 = Vec4 r1 g1 b1 (al1 * fade1)
                      Vec3 abx aby abz = v3Sub a.rsiBaseWorld camPos
                      Vec3 atx aty atz = v3Sub a.rsiTipWorld camPos
                      Vec3 bbx bby bbz = v3Sub b.rsiBaseWorld camPos
                      Vec3 btx bty btz = v3Sub b.rsiTipWorld camPos
                      t0 = 1.0 - fade0
                      t1 = 1.0 - fade1
                      v0 = FxVertex (Vec4 abx aby abz 1.0) (Vec4 u0 0.0 1.0 t0) c0
                      v1 = FxVertex (Vec4 atx aty atz 1.0) (Vec4 u0 1.0 1.0 t0) c0
                      v2 = FxVertex (Vec4 btx bty btz 1.0) (Vec4 u1 1.0 1.0 t1) c1
                      v3 = FxVertex (Vec4 bbx bby bbz 1.0) (Vec4 u1 0.0 1.0 t1) c1
                   in [v0, v1, v2, v0, v2, v3]
             in concatMap mkPair (zip [0 :: Int ..] (zip ss (drop 1 ss)))

phase9bRenderGraphPasses :: [Text]
phase9bRenderGraphPasses = ["particle_sim_compute", "fx_translucent_particles", "fx_translucent_ribbons"]

particlesFxFlipbookFrame :: Float -> ParticlesFxConfig -> (Int, Vec4)
particlesFxFlipbookFrame tSec cfg = quantizeFlipbookFrame tSec cfg.pfcFlipbook
