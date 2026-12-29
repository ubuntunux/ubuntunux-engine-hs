{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | True 2D `256x256` Radix-2 Butterfly IFFT Ocean Simulation pass (`StoneAge Ultra`).
module Ubx.Render.Vk.IfftOceanPass
  ( IfftOceanResources (..)
  , createIfftOceanResources
  , recordIfftOceanSim
  , destroyIfftOceanResources
  )
where

import Control.Monad (unless, when)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Vector qualified as V
import Data.Word (Word32)
import GHC.Float (castFloatToWord32)
import Ubx.Render.UltraOptions (UltraRenderOptions (..))
import Ubx.Render.Vk.ComputeStage
  ( ComputeStage (..)
  , createComputeStage
  , destroyComputeStage
  , dispatchComputeGroups
  , writeCsStorageImg
  )
import Ubx.Render.Vk.Context (VkContext (..))
import Ubx.Render.Vk.DeferredSetup (barrierColor2)
import Ubx.Render.Vk.Resources (GpuImage (..), createImage2D, destroyImage)
import Vulkan.Core10 qualified as Vk
import Vulkan.Core13 qualified as Vk13
import Vulkan.Zero (zero)

fw :: Float -> Word32
fw = castFloatToWord32

oceanGrid :: Word32
oceanGrid = 256

data IfftOceanResources = IfftOceanResources
  { iorPool :: !Vk.DescriptorPool
  , iorSpecHeight :: !GpuImage
  , iorSpecDispXz :: !GpuImage
  , iorMidHeight :: !GpuImage
  , iorMidDispXz :: !GpuImage
  , iorDispFoam :: !GpuImage
  , iorNormalVar :: !GpuImage
  , iorInitStage :: !ComputeStage
  , iorHorizStage :: !ComputeStage
  , iorVertStage :: !ComputeStage
  }

createIfftOceanResources ::
  VkContext ->
  ByteString ->
  ByteString ->
  IO IfftOceanResources
createIfftOceanResources ctx initSpv butterflySpv = do
  let dev = ctx.vcDevice
      uRw =
        Vk.IMAGE_USAGE_STORAGE_BIT
          .|. Vk.IMAGE_USAGE_SAMPLED_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_SRC_BIT
          .|. Vk.IMAGE_USAGE_TRANSFER_DST_BIT
      asp = Vk.IMAGE_ASPECT_COLOR_BIT
  specH <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R32G32B32A32_SFLOAT uRw asp
  specD <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R32G32B32A32_SFLOAT uRw asp
  midH <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R32G32B32A32_SFLOAT uRw asp
  midD <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R32G32B32A32_SFLOAT uRw asp
  dispF <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R16G16B16A16_SFLOAT uRw asp
  normV <- createImage2D ctx oceanGrid oceanGrid Vk.FORMAT_R16G16B16A16_SFLOAT uRw asp
  pool <-
    Vk.createDescriptorPool
      dev
      ( zero
          { Vk.maxSets = 4
          , Vk.poolSizes = V.singleton (Vk.DescriptorPoolSize Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE 20)
          }
      )
      Nothing
  initSt <-
    createComputeStage
      dev
      pool
      [ (0, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE)
      , (1, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE)
      ]
      32
      initSpv
      "main"
  let btBinds = [(i, Vk.DESCRIPTOR_TYPE_STORAGE_IMAGE) | i <- [0 .. 5 :: Word32]]
  horizSt <- createComputeStage dev pool btBinds 32 butterflySpv "main"
  vertSt <- createComputeStage dev pool btBinds 32 butterflySpv "main"

  writeCsStorageImg dev initSt.csDescSet 0 specH.giView
  writeCsStorageImg dev initSt.csDescSet 1 specD.giView

  writeCsStorageImg dev horizSt.csDescSet 0 specH.giView
  writeCsStorageImg dev horizSt.csDescSet 1 specD.giView
  writeCsStorageImg dev horizSt.csDescSet 2 midH.giView
  writeCsStorageImg dev horizSt.csDescSet 3 midD.giView
  writeCsStorageImg dev horizSt.csDescSet 4 dispF.giView
  writeCsStorageImg dev horizSt.csDescSet 5 normV.giView

  writeCsStorageImg dev vertSt.csDescSet 0 midH.giView
  writeCsStorageImg dev vertSt.csDescSet 1 midD.giView
  writeCsStorageImg dev vertSt.csDescSet 2 specH.giView
  writeCsStorageImg dev vertSt.csDescSet 3 specD.giView
  writeCsStorageImg dev vertSt.csDescSet 4 dispF.giView
  writeCsStorageImg dev vertSt.csDescSet 5 normV.giView

  pure (IfftOceanResources pool specH specD midH midD dispF normV initSt horizSt vertSt)

recordIfftOceanSim ::
  Vk.CommandBuffer ->
  IfftOceanResources ->
  Float ->
  UltraRenderOptions ->
  IO ()
recordIfftOceanSim cmd res timeSec opts = do
  let comp = Vk13.PIPELINE_STAGE_2_COMPUTE_SHADER_BIT
      fragComp = Vk13.PIPELINE_STAGE_2_VERTEX_SHADER_BIT .|. Vk13.PIPELINE_STAGE_2_FRAGMENT_SHADER_BIT .|. comp
      wr = Vk13.ACCESS_2_SHADER_WRITE_BIT
      rd = Vk13.ACCESS_2_SHADER_READ_BIT
      toGen img =
        barrierColor2 cmd img.giImage Vk.IMAGE_LAYOUT_UNDEFINED Vk.IMAGE_LAYOUT_GENERAL wr comp
      genToGen img =
        barrierColor2 cmd img.giImage Vk.IMAGE_LAYOUT_GENERAL Vk.IMAGE_LAYOUT_GENERAL (rd .|. wr) comp
      toRead img =
        barrierColor2
          cmd
          img.giImage
          Vk.IMAGE_LAYOUT_GENERAL
          Vk.IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
          rd
          fragComp
  mapM_
    toGen
    [ res.iorSpecHeight
    , res.iorSpecDispXz
    , res.iorMidHeight
    , res.iorMidDispXz
    , res.iorDispFoam
    , res.iorNormalVar
    ]
  when opts.uroEnableOceanIfft $ do
    -- 1. Phillips/JONSWAP spectrum + time dispersion
    dispatchComputeGroups
      cmd
      res.iorInitStage
      [oceanGrid, fw timeSec, fw 14.0, fw 36.0, fw 0.8, fw 0.6, fw 0.55, fw 0.2]
      16
      16
      1
    genToGen res.iorSpecHeight
    genToGen res.iorSpecDispXz
    -- 2. Horizontal 1D radix-2 butterfly IFFT (256 workgroups x 256 threads)
    dispatchComputeGroups
      cmd
      res.iorHorizStage
      [oceanGrid, 0, fw 0.55, fw timeSec, fw 0.2, fw 36.0, 0, 0]
      oceanGrid
      1
      1
    genToGen res.iorMidHeight
    genToGen res.iorMidDispXz
    -- 3. Vertical 1D radix-2 butterfly IFFT + sign flip + Jacobian foam + slope variance
    dispatchComputeGroups
      cmd
      res.iorVertStage
      [oceanGrid, 1, fw 0.55, fw timeSec, fw 0.2, fw 36.0, 0, 0]
      oceanGrid
      1
      1
  unless opts.uroEnableOceanIfft $ do
    let tr = Vk13.PIPELINE_STAGE_2_TRANSFER_BIT
        trWr = Vk13.ACCESS_2_TRANSFER_WRITE_BIT
        subRng = V.singleton (Vk.ImageSubresourceRange Vk.IMAGE_ASPECT_COLOR_BIT 0 1 0 1)
    barrierColor2
      cmd
      res.iorDispFoam.giImage
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      trWr
      tr
    barrierColor2
      cmd
      res.iorNormalVar.giImage
      Vk.IMAGE_LAYOUT_GENERAL
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      trWr
      tr
    Vk.cmdClearColorImage
      cmd
      res.iorDispFoam.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (Vk.Float32 0.0 0.0 0.0 0.0)
      subRng
    Vk.cmdClearColorImage
      cmd
      res.iorNormalVar.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      (Vk.Float32 0.0 1.0 0.0 0.0)
      subRng
    barrierColor2
      cmd
      res.iorDispFoam.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      wr
      comp
    barrierColor2
      cmd
      res.iorNormalVar.giImage
      Vk.IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL
      Vk.IMAGE_LAYOUT_GENERAL
      wr
      comp
  toRead res.iorDispFoam
  toRead res.iorNormalVar

destroyIfftOceanResources :: VkContext -> IfftOceanResources -> IO ()
destroyIfftOceanResources ctx res = do
  let dev = ctx.vcDevice
  mapM_ (destroyComputeStage dev) [res.iorVertStage, res.iorHorizStage, res.iorInitStage]
  Vk.destroyDescriptorPool dev res.iorPool Nothing
  mapM_
    (destroyImage ctx)
    [ res.iorNormalVar
    , res.iorDispFoam
    , res.iorMidDispXz
    , res.iorMidHeight
    , res.iorSpecDispXz
    , res.iorSpecHeight
    ]
