-- | Shared types and constants for GPU particles, weapon ribbons, native `1.0x` HUD/DebugWire, and `present_srgb`.
module Ubx.Render.Vk.ParticlesOverlayTypes
  ( ParticlesOverlayResources (..)
  , fw
  , maxParticles
  , maxRibbonVerts
  , maxWireVerts
  , hudW
  , hudH
  , defaultSeedParticles
  )
where

import Data.IORef (IORef)
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Float (castFloatToWord32)
import Ubx.Core.Math (Vec4 (..))
import Ubx.Render.Font (FontAtlas)
import Ubx.Render.Vk.ComputeStage (ComputeStage)
import Ubx.Render.Vk.FullGfxTypes (GpuParticle (..))
import Ubx.Render.Vk.Resources (GpuBuffer, GpuImage)
import Vulkan.Core10 qualified as Vk

fw :: Float -> Word32
fw = castFloatToWord32

maxParticles, maxRibbonVerts, maxWireVerts :: Int
maxParticles = 256
maxRibbonVerts = 1024
maxWireVerts = 2048

hudW, hudH :: Word32
hudW = 512
hudH = 112

defaultSeedParticles :: [GpuParticle]
defaultSeedParticles =
  [ let ring = fromIntegral i * 0.245 :: Float
        r = 1.2 + fromIntegral (i `mod` 5) * 0.55
        warm = even i
        c0 = if warm then Vec4 1.8 0.82 0.22 0.95 else Vec4 0.35 1.15 1.9 0.90
        c1 = if warm then Vec4 0.9 0.18 0.05 0.0 else Vec4 0.12 0.45 1.2 0.0
     in GpuParticle
          ( Vec4
              (cos ring * r)
              (0.35 + fromIntegral (i `mod` 4) * 0.4)
              (sin ring * r)
              (1.6 + fromIntegral (i `mod` 7) * 0.35)
          )
          ( Vec4
              (cos ring * 0.25)
              (1.2 + fromIntegral (i `mod` 4) * 0.4)
              (sin ring * 0.25)
              (fromIntegral (i `mod` 16) * 0.11)
          )
          c0
          c1
          (Vec4 0.24 0.06 (-0.35) 1.0)
  | i <- [0 .. maxParticles - 1]
  ]

data ParticlesOverlayResources = ParticlesOverlayResources
  { porPool :: !Vk.DescriptorPool
  , porParticleCount :: !Word32
  , porParticleSsbo :: !GpuBuffer
  , porParticleVbo :: !GpuBuffer
  , porRibbonVbo :: !GpuBuffer
  , porRibbonVertCount :: !(IORef Word32)
  , porParticleSimStage :: !ComputeStage
  , porFxPipeLayout :: !Vk.PipelineLayout
  , porFxPipeline :: !Vk.Pipeline
  , porWireVbo :: !GpuBuffer
  , porWirePipeLayout :: !Vk.PipelineLayout
  , porWirePipeline :: !Vk.Pipeline
  , porHudImg :: !GpuImage
  , porHudStaging :: !GpuBuffer
  , porHudVbo :: !GpuBuffer
  , porHudSetLayout :: !Vk.DescriptorSetLayout
  , porHudSet :: !Vk.DescriptorSet
  , porHudSampler :: !Vk.Sampler
  , porHudPipeLayout :: !Vk.PipelineLayout
  , porHudPipeline :: !Vk.Pipeline
  , porFontAtlas :: !FontAtlas
  , porLastHudLines :: !(IORef [Text])
  , porPresentSetLayout :: !Vk.DescriptorSetLayout
  , porPresentSet :: !Vk.DescriptorSet
  , porPresentPipeLayout :: !Vk.PipelineLayout
  , porPresentPipeline :: !Vk.Pipeline
  , porPresentFormat :: !Vk.Format
  , porDispW :: !Word32
  , porDispH :: !Word32
  }
