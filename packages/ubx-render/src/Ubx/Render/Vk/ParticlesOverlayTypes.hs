-- | Shared types and constants for GPU particles, native `1.0x` HUD/DebugWire, and `present_srgb`.
module Ubx.Render.Vk.ParticlesOverlayTypes
  ( ParticlesOverlayResources (..)
  , fw
  , maxParticles
  , maxWireVerts
  , hudW
  , hudH
  )
where

import Data.Word (Word32)
import GHC.Float (castFloatToWord32)
import Ubx.Render.Font (FontAtlas)
import Ubx.Render.Vk.ComputeStage (ComputeStage)
import Ubx.Render.Vk.Resources (GpuBuffer, GpuImage)
import Vulkan.Core10 qualified as Vk

fw :: Float -> Word32
fw = castFloatToWord32

maxParticles, maxWireVerts :: Int
maxParticles = 256
maxWireVerts = 2048

hudW, hudH :: Word32
hudW = 512
hudH = 112

data ParticlesOverlayResources = ParticlesOverlayResources
  { porPool :: !Vk.DescriptorPool
  , porParticleCount :: !Word32
  , porParticleSsbo :: !GpuBuffer
  , porParticleVbo :: !GpuBuffer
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
  , porPresentSetLayout :: !Vk.DescriptorSetLayout
  , porPresentSet :: !Vk.DescriptorSet
  , porPresentPipeLayout :: !Vk.PipelineLayout
  , porPresentPipeline :: !Vk.Pipeline
  , porPresentFormat :: !Vk.Format
  , porDispW :: !Word32
  , porDispH :: !Word32
  }
