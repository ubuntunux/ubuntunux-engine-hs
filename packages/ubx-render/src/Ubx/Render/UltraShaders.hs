-- | Loads/cooks and reflects the complete `StoneAge Ultra` SPIR-V shader bundle.
module Ubx.Render.UltraShaders
  ( UltraShaderReport (..)
  , UltraShaderBundle (..)
  , loadUltraShaderBundle
  )
where

import Data.Aeson (ToJSON (..), eitherDecodeStrict', object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Ubx.Core.Schema (ShaderReflectArtifact (..), ShaderReflectData (..), validateShaderArtifact)
import Ubx.Render.Phase7bShaders (Phase7bCoreBinaries, loadPhase7bShaderSuite)
import Ubx.Render.Phase7cShaders (Phase7cCoreBinaries, loadPhase7cShaderSuite)
import Ubx.Render.Phase7dShaders (Phase7dCoreBinaries, loadPhase7dShaderSuite)
import Ubx.Render.Shaders (loadOrCookShaderSource, resolveShaderReflectPath)
import Ubx.Render.Types (ShaderBinaryPair (..))

data UltraShaderReport = UltraShaderReport
  { usrTotalStages :: !Int
  , usrMaxPushConstantBytes :: !Int
  , usrDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UltraShaderReport where
  toJSON r =
    object
      [ "total_stages" .= r.usrTotalStages
      , "max_push_constant_bytes" .= r.usrMaxPushConstantBytes
      , "diagnostics" .= r.usrDiagnostics
      ]

data UltraShaderBundle = UltraShaderBundle
  { usbP7b :: !Phase7bCoreBinaries
  , usbP7c :: !Phase7cCoreBinaries
  , usbP7d :: !Phase7dCoreBinaries
  , usbHizCullUltra :: !ByteString
  , usbShadowDepthUltra :: !ShaderBinaryPair
  , usbGbufferSkinnedUltra :: !ShaderBinaryPair
  , usbFftOceanInit :: !ByteString
  , usbFftOceanButterfly :: !ByteString
  , usbBrdfLut :: !ByteString
  , usbClusterCullLights :: !ByteString
  , usbDeferredLightingUltra :: !ByteString
  , usbFroxelInjectUltra :: !ByteString
  , usbAtmoMultiScatter :: !ByteString
  , usbAtmoUltraComposite :: !ByteString
  , usbWaterUltra :: !ShaderBinaryPair
  , usbDownsampleMips :: !ByteString
  , usbTaauResolve :: !ByteString
  , usbRcasHdr :: !ByteString
  , usbMotionBlur :: !ByteString
  , usbBokehDof :: !ByteString
  , usbBloomDualFilter :: !ByteString
  , usbGodRays :: !ByteString
  , usbAutoExposure :: !ByteString
  , usbTonemapGrade :: !ByteString
  , usbStylizedOutline :: !ByteString
  , usbRetro16Bit :: !ByteString
  , usbLookdevPostFx :: !ByteString
  , usbParticleSim :: !ByteString
  , usbFxTranslucent :: !ShaderBinaryPair
  , usbSprite2d :: !ShaderBinaryPair
  , usbDebugWire :: !ShaderBinaryPair
  , usbPresentSrgb :: !ShaderBinaryPair
  , usbUiComponent :: !ShaderBinaryPair
  , usbAovInspector :: !ByteString
  , usbShaderSource :: !Text
  , usbSpirvDir :: !(Maybe FilePath)
  }

loadOne ::
  Maybe FilePath ->
  FilePath ->
  FilePath ->
  Text ->
  Maybe Text ->
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (ByteString, Text, Int))
loadOne mSpirvDir root relSrc stage mEp mInc spvName = do
  eSpv <- loadOrCookShaderSource mSpirvDir root relSrc stage mEp mInc spvName
  case eSpv of
    Left err -> pure (Left err)
    Right spv -> do
      mRef <- resolveShaderReflectPath mSpirvDir root spvName
      case mRef of
        Nothing -> pure (Left ("missing reflection sidecar for " <> T.pack spvName))
        Just refPath -> do
          rb <- BS.readFile refPath
          pure $ do
            art <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact rb)
            validateShaderArtifact art spv
            let pc = fromIntegral art.sraReflection.srPushConstantBytes
            if pc > 128
              then Left (T.pack spvName <> ": push constants exceed 128B (" <> T.pack (show pc) <> ")")
              else Right (spv, art.sraEntryPoint, pc)

loadComp :: Maybe FilePath -> FilePath -> Text -> FilePath -> IO (Either Text (ByteString, Int))
loadComp mSpirv root name relSrc = do
  e <- loadOne mSpirv root relSrc "comp" Nothing Nothing (T.unpack name <> ".comp.spv")
  pure (fmap (\(b, _, pc) -> (b, pc)) e)

loadPair ::
  Maybe FilePath -> FilePath -> Text -> FilePath -> IO (Either Text (ShaderBinaryPair, Int))
loadPair mSpirv root name relSrc = do
  ev <-
    loadOne
      mSpirv
      root
      relSrc
      "vert"
      (Just "vs_main")
      (Just "slang/common")
      (T.unpack name <> ".vert.spv")
  ef <-
    loadOne
      mSpirv
      root
      relSrc
      "frag"
      (Just "fs_main")
      (Just "slang/common")
      (T.unpack name <> ".frag.spv")
  pure $ do
    (vb, vEp, vpc) <- ev
    (fb, fEp, fpc) <- ef
    Right (ShaderBinaryPair name vb fb vEp fEp, max vpc fpc)

loadUltraShaderBundle ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (UltraShaderReport, UltraShaderBundle))
loadUltraShaderBundle mSpirv root = do
  hasBundled <-
    doesFileExist (root </> "shaders" </> "spirv" </> "full_gfx" </> "deferred_lighting_ultra.comp.spv")
  let shaderSrc = if isJust mSpirv || hasBundled then "precompiled_spirv" else "precompiled_spirv_cache"
  e7b <- loadPhase7bShaderSuite mSpirv root
  e7c <- loadPhase7cShaderSuite mSpirv root
  e7d <- loadPhase7dShaderSuite mSpirv root
  cHiz <- loadComp mSpirv root "hiz_cull_compact_ultra" "glsl/culling/hiz_cull_compact_ultra.comp"
  cOceanInit <- loadComp mSpirv root "fft_ocean_init" "glsl/ocean/fft_ocean_init.comp"
  cOceanBt <- loadComp mSpirv root "fft_ocean_butterfly" "glsl/ocean/fft_ocean_butterfly.comp"
  cBrdf <- loadComp mSpirv root "brdf_lut" "glsl/lighting/brdf_lut.comp"
  cCluster <- loadComp mSpirv root "cluster_cull_lights" "glsl/lighting/cluster_cull_lights.comp"
  cDefUltra <-
    loadComp mSpirv root "deferred_lighting_ultra" "glsl/lighting/deferred_lighting_ultra.comp"
  cFroxUltra <-
    loadComp mSpirv root "froxel_inject_atlas_ultra" "glsl/volumetrics/froxel_inject_atlas_ultra.comp"
  cAtmoMs <- loadComp mSpirv root "atmo_multi_scatter" "glsl/atmosphere/atmo_multi_scatter.comp"
  cAtmoUltra <-
    loadComp mSpirv root "atmo_ultra_composite" "glsl/atmosphere/atmo_ultra_composite.comp"
  cDownMips <- loadComp mSpirv root "downsample_mips" "glsl/postfx/downsample_mips.comp"
  cTaau <- loadComp mSpirv root "taau_resolve" "glsl/postfx/taau_resolve.comp"
  cRcas <- loadComp mSpirv root "rcas_hdr" "glsl/postfx/rcas_hdr.comp"
  cMblur <- loadComp mSpirv root "motion_blur" "glsl/postfx/motion_blur.comp"
  cDof <- loadComp mSpirv root "bokeh_dof" "glsl/postfx/bokeh_dof.comp"
  cBloom <- loadComp mSpirv root "bloom_dual_filter" "glsl/postfx/bloom_dual_filter.comp"
  cGod <- loadComp mSpirv root "god_rays" "glsl/postfx/god_rays.comp"
  cExp <- loadComp mSpirv root "auto_exposure" "glsl/postfx/auto_exposure.comp"
  cTone <- loadComp mSpirv root "tonemap_grade" "glsl/postfx/tonemap_grade.comp"
  cOut <- loadComp mSpirv root "stylized_outline" "glsl/postfx/stylized_outline.comp"
  cRetro <- loadComp mSpirv root "retro_16bit" "glsl/postfx/retro_16bit.comp"
  cFilm <- loadComp mSpirv root "lookdev_postfx" "glsl/postfx/lookdev_postfx.comp"
  cPart <- loadComp mSpirv root "particle_sim" "glsl/fx/particle_sim.comp"
  cAov <- loadComp mSpirv root "aov_inspector" "glsl/postfx/aov_inspector.comp"
  pShadow <- loadPair mSpirv root "shadow_depth_ultra" "slang/passes/shadow_depth_ultra.slang"
  pSkin <- loadPair mSpirv root "gbuffer_skinned_ultra" "slang/passes/gbuffer_skinned_ultra.slang"
  pWater <- loadPair mSpirv root "water_ultra" "slang/passes/water_ultra.slang"
  pFx <- loadPair mSpirv root "fx_translucent" "slang/passes/fx_translucent.slang"
  pSprite <- loadPair mSpirv root "sprite_2d" "slang/passes/sprite_2d.slang"
  pWire <- loadPair mSpirv root "debug_wire" "slang/passes/debug_wire.slang"
  pPres <- loadPair mSpirv root "present_srgb" "slang/passes/present_srgb.slang"
  pUi <- loadPair mSpirv root "ui_component" "slang/passes/ui_component.slang"
  pure $ do
    (_, b7b) <- e7b
    (_, b7c) <- e7c
    (_, b7d) <- e7d
    (hiz, pc0) <- cHiz
    (oi, pc1) <- cOceanInit
    (ob, pc2) <- cOceanBt
    (brdf, pc3) <- cBrdf
    (clu, pc4) <- cCluster
    (defU, pc5) <- cDefUltra
    (froxU, pc6) <- cFroxUltra
    (atmoMs, pc7) <- cAtmoMs
    (atmoU, pc8) <- cAtmoUltra
    (dnM, pc9) <- cDownMips
    (taau, pc10) <- cTaau
    (rcas, pc11) <- cRcas
    (mb, pc12) <- cMblur
    (dof, pc13) <- cDof
    (blm, pc14) <- cBloom
    (god, pc15) <- cGod
    (aexp, pc16) <- cExp
    (tone, pc17) <- cTone
    (outl, pc18) <- cOut
    (ret, pc19) <- cRetro
    (film, pc20) <- cFilm
    (part, pc21) <- cPart
    (aov, pc22) <- cAov
    (shP, pc23) <- pShadow
    (skP, pc24) <- pSkin
    (wP, pc25) <- pWater
    (fxP, pc26) <- pFx
    (spP, pc27) <- pSprite
    (dwP, pc28) <- pWire
    (prP, pc29) <- pPres
    (uiP, pc30) <- pUi
    let pcs =
          [ pc0
          , pc1
          , pc2
          , pc3
          , pc4
          , pc5
          , pc6
          , pc7
          , pc8
          , pc9
          , pc10
          , pc11
          , pc12
          , pc13
          , pc14
          , pc15
          , pc16
          , pc17
          , pc18
          , pc19
          , pc20
          , pc21
          , pc22
          , pc23
          , pc24
          , pc25
          , pc26
          , pc27
          , pc28
          , pc29
          , pc30
          ]
        maxPc = maximum pcs
        bundle =
          UltraShaderBundle
            b7b
            b7c
            b7d
            hiz
            shP
            skP
            oi
            ob
            brdf
            clu
            defU
            froxU
            atmoMs
            atmoU
            wP
            dnM
            taau
            rcas
            mb
            dof
            blm
            god
            aexp
            tone
            outl
            ret
            film
            part
            fxP
            spP
            dwP
            prP
            uiP
            aov
            shaderSrc
            mSpirv
    Right (UltraShaderReport 39 maxPc [], bundle)
