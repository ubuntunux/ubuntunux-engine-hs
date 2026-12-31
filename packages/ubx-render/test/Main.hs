module Main (main) where

import Control.Monad (when)
import Data.Aeson (eitherDecodeStrict')
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Vector.Storable qualified as VS
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word8)
import Foreign.Storable (sizeOf)
import System.Directory (doesFileExist)
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math (Aabb (..), Transform (..), Vec3 (..), Vec4 (..), v3Zero)
import Ubx.Core.Schema
  ( DebugPrimitive (..)
  , HeightField (..)
  , Sprite2dDrawCmd (..)
  , UiDrawCmd (..)
  )
import Ubx.Render
import Ubx.Render.UltraOptions
import Vulkan.Core10 qualified as Vk

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-render"
      [ testCase "11-feature RenderGraph compiles barriers and culls disabled passes" $ do
          let gFull = compileRenderGraph (Set.fromList allRenderFeatures)
          length gFull.crgActivePasses @?= 11
          length gFull.crgCulledFeatures @?= 0
          assertBool "auto barriers emitted" (not (null gFull.crgBarriers))
          let gMin = compileRenderGraph (Set.fromList [FeatureZPrepass, FeatureMainPbr])
          length gMin.crgActivePasses @?= 2
          length gMin.crgCulledFeatures @?= 9
          gMin.crgBarriers @?= [CompiledBarrier ResSceneDepth "z_prepass" "main_pbr"]
          assertBool "transient alias pairs computed" (gFull.crgTransientAliases > 0)
          length allRenderResources @?= 7
          renderResourceName ResPresentTarget @?= "present_target"
      , testCase "L1VramPool enforces budget & ZeroPopLod applies SSE ±10% hysteresis" $ do
          let p0 = newL1VramPool 100
          case allocVramSlot "tex_a" 60 True p0 of
            Left e -> assertFailure (show e)
            Right p1 -> do
              p1.l1MipTailPromotions @?= 1
              assertBool "over-budget rejected" $
                case allocVramSlot "tex_b" 60 False p1 of
                  Left _ -> True
                  Right _ -> False
          fst (selectLodWithHysteresis 0 210.0) @?= 0
          fst (selectLodWithHysteresis 0 180.0) @?= 1
          fst (selectLodWithHysteresis 1 230.0) @?= 1
          fst (selectLodWithHysteresis 1 260.0) @?= 0
      , testCase "65-bone palette cap & dynamic weapon socket transform swap" $ do
          let pal = identityBonePalette 99
          length pal.bpMatrices @?= 65
          let sock =
                SocketAttachment
                  "hand_r"
                  12
                  "great_dino_lance"
                  (Vec4 0.9 0.7 0.2 1.0)
                  (Vec3 1 2 0)
                  (Vec3 0.5 3.0 0.5)
              tr = computeSocketWorldTransform (Transform (Vec3 0 0 0) v3Zero (Vec3 1 1 1)) pal sock
          tr.trPosition @?= Vec3 1 2 0
      , testCase "12fps pyro flipbook quantizes 60fps gameplay time into 5-tick cels" $ do
          fst (quantizeFlipbookFrame 0.0 defaultPyroFlipbook) @?= 0
          fst (quantizeFlipbookFrame (4 / 60) defaultPyroFlipbook) @?= 0
          fst (quantizeFlipbookFrame (5 / 60) defaultPyroFlipbook) @?= 1
          fst (quantizeFlipbookFrame 10.0 defaultPyroFlipbook) @?= 15
      , testCase "LookDevPostFx Film vs Clean changes SSIM and clamps peak luminance" $ do
          let img :: VS.Vector Word8
              img = VS.generate (32 * 32 * 4) (\i -> if i `mod` 4 == 3 then 255 else 245)
              film = applyLookDevPostFx defaultTokusatsuFilmSettings 32 32 img
              clean = applyLookDevPostFx defaultClean3dSettings 32 32 img
          computeSsimRgba 32 32 img clean @?= 1.0
          assertBool "film differs from clean" (computeSsimRgba 32 32 film clean < 0.99)
          assertBool
            "flash clamp caps peak <= 235"
            (VS.all (<= 235) (VS.ifilter (\i _ -> i `mod` 4 /= 3) film))
      , testCase "Korean TTF 4x font atlas rasterizes Hangul glyphs cleanly" $ do
          atlas <- buildTextFontAtlas 18 ["초합체! 다이노 랜서 V"]
          assertBool "atlas covers Hangul char" (length atlas.faGlyphs >= 8)
      , testCase "DualResolutionConfig rounds extents and computes mip LOD bias" $ do
          let d1 = mkDualResolutionConfig 640 360 0.67
          d1.drcInternalWidth @?= 429
          d1.drcInternalHeight @?= 241
          assertBool "mip LOD bias < -0.5" (d1.drcMipLodBias < (-0.5))
          let d2 = mkDualResolutionConfig 800 450 0.67
          d2.drcInternalWidth @?= 536
          d2.drcInternalHeight @?= 302
          let dClamp = mkDualResolutionConfig 640 360 0.1
          dClamp.drcRenderScale @?= 0.5
          dClamp.drcInternalWidth @?= 320
          dClamp.drcInternalHeight @?= 180
      , testCase "AovPushConstants is 48 bytes and clamps PiP rects" $ do
          sizeOf (mkAovPushConstants defaultAovInspectConfig AovTexture2D 640 360) @?= 48
          let cfg = defaultAovInspectConfig {aicPipRect = Just (0.75, 0.75, 0.5, 0.5)}
              pc = mkAovPushConstants cfg AovTexture2DArray 640 360
          pc.apcViewType @?= 5
          pc.apcRectX @?= 480
          pc.apcRectY @?= 270
          pc.apcRectW @?= 160
          pc.apcRectH @?= 90
      , testCase "Vk.Allocator aliases non-overlapping images & Vk.Transfer signals timeline (VVL 0/0)" $ do
          eCtx <- createVkContext (RendererConfig "ubx-render-phase7a-test" 64 64 True True) [] False
          case eCtx of
            Left err -> assertFailure (show err)
            Right ctx -> do
              xfer <- benchmarkAsyncTransfer ctx 65536
              assertBool "timeline incremented" (xfer.tbrTimelineValue >= 1)
              xfer.tbrBytesUploaded @?= 65536
              let usage = Vk.IMAGE_USAGE_COLOR_ATTACHMENT_BIT .|. Vk.IMAGE_USAGE_SAMPLED_BIT
                  specs =
                    [ AliasedImageSpec "t0" 256 256 Vk.FORMAT_R8G8B8A8_UNORM usage Vk.IMAGE_ASPECT_COLOR_BIT 0 0
                    , AliasedImageSpec "t1" 256 256 Vk.FORMAT_R8G8B8A8_UNORM usage Vk.IMAGE_ASPECT_COLOR_BIT 1 2
                    , AliasedImageSpec "t2" 256 256 Vk.FORMAT_R8G8B8A8_UNORM usage Vk.IMAGE_ASPECT_COLOR_BIT 3 3
                    ]
              pool <- allocateAliasedImages ctx specs
              pool.atpBlockCount @?= 1
              assertBool "saved VRAM bytes > 0" (pool.atpSavedBytes > 0)
              freeAliasedPool ctx pool
              vc <- readValidationCounters ctx
              destroyVkContext ctx
              vc.vcErrors @?= 0
              vc.vcWarnings @?= 0
      , testCase "Phase 7-B GPU struct sizes match bindless.slang & DynamicSurfaceStamp gate" $ do
          sizeOf (undefined :: GlobalFrameUniform) @?= 272
          sizeOf (undefined :: InstanceDataGpu) @?= 176
          sizeOf (undefined :: MaterialDataGpu) @?= 128
          sizeOf (undefined :: GBufferPushConstants) @?= 16
          sizeOf (undefined :: MinZPushConstants) @?= 16
          sizeOf (undefined :: CullPushConstants) @?= 112
          let s0 = newDynamicSurfaceStamp 256
          assertBool "clean frame disabled" (not (isStampFeatureEnabled s0))
          let s1 =
                markStampDirty
                  (DynamicSurfaceStampRequest "floor" (0.5, 0.5) 0.1 (1, 0, 0, 1) 0.0)
                  s0
          assertBool "dirty frame enabled" (isStampFeatureEnabled s1)
          let (cnt, s2) = clearStampDirty s1
          cnt @?= 1
          assertBool "cleared frame disabled" (not (isStampFeatureEnabled s2))
      , testCase "Phase 7-C GPU struct sizes, CSM cascades, DPSM atlas, & LightProbeScheduler" $ do
          sizeOf (undefined :: DeferredDecalGpu) @?= 96
          sizeOf (undefined :: LightDataGpu) @?= 48
          sizeOf (undefined :: DeferredLightingUniform) @?= 240
          sizeOf (undefined :: GiCameraUbo) @?= 192
          let csm = buildTexelSnappedCsmCascades (Vec3 0.45 0.78 0.42) (Vec3 0 5 (-14)) 0.2 160.0 0.65 2048
          length csm.tsccSplitDepthsM @?= 4
          length csm.tsccCascadeMatrices @?= 4
          let dpsm = newDpsmAtlasLayout 1024 256
          dpsm.dpsmMaxLights @?= 8
          assertBool "front & back tiles exist" (dpsmTileUvRect dpsm 0 False /= dpsmTileUvRect dpsm 0 True)
          dpsmTileUvRect dpsm 8 False @?= Nothing
          let s0 = defaultLightProbeScheduler
          assertBool "initial rebuild" (probeShouldRebuild s0 0.25)
          let s1 = probeMarkRebuilt 0.25 s0
          assertBool "skip tiny delta" (not (probeShouldRebuild s1 0.255))
          assertBool "rebuild big delta" (probeShouldRebuild s1 0.55)
      , testCase "Phase 7-D GPU struct sizes, atmosphere presets, & rgba16f ACES decoder" $ do
          sizeOf (undefined :: SkyCompositeUniform) @?= 144
          sizeOf (undefined :: FogLightGpu) @?= 32
          assertBool
            "sun elevation day > twilight > night"
            ( atmosphereDay.apSunDir.v3y > atmosphereTwilight.apSunDir.v3y
                && atmosphereTwilight.apSunDir.v3y > atmosphereNight.apSunDir.v3y
            )
          length phase7dRenderGraphPasses @?= 4
          let zeroPx = BS.pack [0, 0, 0, 0, 0, 0, 0, 0x3C]
              onePx = BS.pack [0, 0x3C, 0, 0x3C, 0, 0x3C, 0, 0x3C]
              dec = decodeRgba16fToSrgbRgba8 (zeroPx <> onePx) 1.0
          BS.length dec @?= 8
          BS.index dec 0 @?= 0
          BS.index dec 3 @?= 255
          assertBool "brighter pixel > dark pixel" (BS.index dec 4 > 150)
          BS.index dec 7 @?= 255
      , testCase "StoneAge Ultra options, presets, render graph, showcase determinism, & GPU struct sizes" $ do
          let u = stoneAgeUltraDefaults
          u.uroPreset @?= PresetUltra
          u.uroCsmCascades @?= 4
          u.uroPointShadowMode @?= PointShadowDpsm
          u.uroOceanQuality @?= OceanUltra
          u.uroToneMapping @?= ToneMapAgX
          uroCsmCascades (applyUltraPreset PresetLow u) @?= 1
          uroEnableVolumetricFog (applyUltraPreset PresetMedium u) @?= False
          uroEnableSsgi (applyUltraPreset PresetHigh u) @?= False
          uroPreset (applyUltraPreset PresetUltra (applyUltraPreset PresetLow u)) @?= PresetUltra
          uroPreset (applyUltraPreset PresetCustom u) @?= PresetCustom
          let gFull = compileUltraRenderGraph u
          length gFull.cugActivePasses @?= 13
          length gFull.cugSkippedPasses @?= 0
          let gLow = compileUltraRenderGraph (applyUltraPreset PresetLow u)
          assertBool "low skips froxel fog" (UPassFroxelFog `elem` gLow.cugSkippedPasses)
          sizeOf (undefined :: CullCameraUbo) @?= 160
          sizeOf (undefined :: ClusterCameraUbo) @?= 160
          sizeOf (undefined :: UltraLightingUbo) @?= 720
          sizeOf (undefined :: FroxelUltraUbo) @?= 544
          sizeOf (undefined :: GpuParticle) @?= 80
          sizeOf (undefined :: DebugWireVertex) @?= 28
          sizeOf (undefined :: Sprite2dVertex) @?= 36
          let (_, fiA) = stepShowcaseDirector (1 / 60) 960 540 emptyShowcaseInput initialShowcaseState
              (_, fiB) = stepShowcaseDirector (1 / 60) 960 540 emptyShowcaseInput initialShowcaseState
          fiA @?= fiB
          assertBool "showcase draws populated" (length fiA.sfiDraws >= 16)
          assertBool "showcase lights populated" (length fiA.sfiLights >= 24)
      , testCase "Phase 7-E upscaler Halton jitter, 8-preset 32^3 LUT, feature compiler, & sharpness" $ do
          upscalerBackendKind defaultTaauRcasUpscaler @?= NativeTaauRcas
          upscalerName defaultTaauRcasUpscaler @?= "native_taau_rcas"
          let j0 = upscalerRecommendedJitter defaultTaauRcasUpscaler 0 429 241
              j1 = upscalerRecommendedJitter defaultTaauRcasUpscaler 1 429 241
          assertBool "halton jitter varies across frames" (j0 /= j1)
          let u1 =
                upscalerPrepareFrame
                  (UpscalerFrameInputs 429 241 640 360 j0 0.78 0.72 True)
                  defaultTaauRcasUpscaler
          u1.truFramesPrepared @?= 1
          length allColorGradeLutPresets @?= 8
          let neut = buildColorGradeLut32Rgba16f LutNeutral
              warm = buildColorGradeLut32Rgba16f LutWarmCinematic
          length neut @?= 32 * 32 * 32 * 4
          assertBool "warm LUT differs from neutral" (neut /= warm)
          nextLutPreset LutPastel @?= LutNeutral
          parseLutPreset "warm-cinematic" @?= Just LutWarmCinematic
          parseLutPreset "unknown_lut" @?= Nothing
          let fMin =
                compilePhase7eFeatures
                  (defaultPostFxChainConfig {pfxTaauRcas = defaultTaauRcasConfig {trcEnabled = False}})
          fMin @?= [P7eTonemapGrade]
          let fAll =
                compilePhase7eFeatures
                  defaultPostFxChainConfig
                    { pfxMotionBlur = defaultMotionBlurConfig {mbcEnabled = True}
                    , pfxBokehDof = defaultBokehDofConfig {bdcEnabled = True}
                    , pfxBloomRays = defaultBloomGodRaysConfig {bgrBloomEnabled = True}
                    , pfxOutline = defaultStylizedOutlineConfig {socEnabled = True}
                    , pfxRetro = defaultRetro16BitConfig {rbcEnabled = True}
                    , pfxFilm = defaultTokusatsuFilmConfig {tfcEnabled = True}
                    }
          length fAll @?= 8
          let flatImg :: VS.Vector Word8
              flatImg = VS.replicate (16 * 16 * 4) 128
              checkerImg :: VS.Vector Word8
              checkerImg =
                VS.generate (16 * 16 * 4) $ \i ->
                  let px = i `div` 4
                      x = px `mod` 16
                      y = px `div` 16
                   in if even (x + y) then 255 else 0
          meanLaplacianSharpness 16 16 flatImg @?= 0.0
          assertBool "checkerboard sharpness > 0" (meanLaplacianSharpness 16 16 checkerImg > 0.0)
      , testCase "Phase 7-F UiOverlay quads, DebugWire vertices, HeightField holes, & region sharpness" $ do
          let (uVs, uIs) =
                buildUiOverlayQuads
                  [UiDrawCmd (10.4, 20.6, 100, 30) (0, 0, 1, 1) (Vec4 1 1 1 1) Nothing 0]
                  [Sprite2dDrawCmd (5, 5) (16, 16) (0, 0, 1, 1) (Vec4 1 0 0 1) "ui/ic" 1 True]
          length uVs @?= 8
          length uIs @?= 12
          let prims =
                [ DebugLine (Vec3 0 0 0) (Vec3 1 0 0) (Vec4 1 0 0 1)
                , DebugAabb (Aabb (Vec3 0 0 0) (Vec3 1 1 1)) (Vec4 0 1 0 1)
                , DebugSphere (Vec3 0 1 0) 1.0 (Vec4 0 0 1 1)
                ]
              wVerts = buildDebugWireVertices prims v3Zero (Just (Aabb (Vec3 0 0 0) (Vec3 1 1 1)))
          -- line: 2 + aabb: 24 + sphere(16*3*2): 96 + selection aabb: 24 = 146 verts
          length wVerts @?= 146
          let hf =
                HeightField
                  3
                  3
                  1.0
                  0.0
                  0.0
                  (VU.replicate 9 0.0)
                  (VU.fromList [False, False, False, False, True, False, False, False, False])
              hfMesh = buildHeightFieldMesh hf
          length hfMesh.lmdVertices @?= 9
          length hfMesh.lmdIndices @?= 0
          let hfSolid = hf {hfHoleMask = VU.replicate 9 False}
          length (buildHeightFieldMesh hfSolid).lmdIndices @?= 24
          let checker =
                VS.generate (16 * 16 * 4) $ \i ->
                  let px = i `div` 4
                   in if even ((px `mod` 16) + (px `div` 16)) then 255 else 0
          assertBool "sub-region sharpness > 0" (regionLaplacianSharpness 16 16 checker 2 2 10 10 > 0.0)
          regionLaplacianSharpness 16 16 (VS.replicate (16 * 16 * 4) 50) 2 2 10 10 @?= 0.0
      , testCase "Phase 9-B FxVertex size, GPU particle seed conversion & ribbon trail tessellation" $ do
          sizeOf (undefined :: FxVertex) @?= 48
          let seeds =
                [ ParticleSeedInput
                    (Vec3 2 3 8)
                    (Vec3 0 1 0)
                    1.0
                    0.3
                    0.1
                    0.5
                    (Vec4 1 0.8 0.2 1)
                    (Vec4 1 0.2 0 0)
                ]
              gpuParts = buildInitialGpuParticles seeds (Vec3 1 1 2)
          length gpuParts @?= 1
          let trails =
                [ RibbonTrailInput
                    "blade"
                    [ RibbonSampleInput (Vec3 0 0 4) (Vec3 0 1 4) 0.0 0.5 (Vec4 0.2 0.9 1 1)
                    , RibbonSampleInput (Vec3 1 0 4) (Vec3 1 1 4) 0.1 0.5 (Vec4 0.2 0.9 1 1)
                    , RibbonSampleInput (Vec3 2 0 4) (Vec3 2 1 4) 0.2 0.5 (Vec4 0.2 0.9 1 1)
                    ]
                ]
              rVerts = buildRibbonTrailVertices trails v3Zero
          length rVerts @?= 12
          length phase9bRenderGraphPasses @?= 3
          fst (particlesFxFlipbookFrame 0.0 defaultParticlesFxConfig) @?= 0
      , testCase "StoneAge parity: DX10 DDS, MaterialInstance, Font LUT, CelestialEnvPc" $ do
          sizeOf (undefined :: CelestialEnvPc) @?= 64
          let lut = stoneagePerceptualAlphaLut 0.90 0.45
          VS.length lut @?= 256
          assertBool "lut monotonic ends" (VS.head lut == 0 && VS.last lut == 255)
          case eitherDecodeStrict'
            ( "{\"font_name\":\"Pretendard\",\"atlas_width\":2048,\"atlas_height\":2048,\"pixel_height\":24,\"glyph_count\":128}" ::
                BS.ByteString
            ) of
            Right (meta :: ExtractedFontMeta) -> do
              meta.efmAtlasWidth @?= 2048
              meta.efmGlyphCount @?= 128
            Left err -> assertFailure err
          case parseMaterialInstanceJson
            "{\"parameters\":{\"_MainTex\":\"albedo.dds\",\"baseColor\":[0.8,0.6,0.4,1.0],\"_Glossiness\":0.75,\"_Metallic\":0.2}}" of
            Right mi -> do
              mi.pmiAlbedoTex @?= Just "albedo.dds"
              assertBool "roughness converted" (abs (mi.pmiRoughness - 0.25) < 1e-4)
              let (bc, _, _, _, _, _) = toMaterialTuple mi
              assertBool "baseColor preserved" (abs (bc.v4x - 0.8) < 1e-4)
            Left err -> assertFailure (show err)
          let cloudPath = "../../assets/textures/precomputed_atmosphere/cloud_3d.dds"
              noisePath = "../../assets/textures/precomputed_atmosphere/noise_3d.dds"
              scatPath = "../../assets/textures/precomputed_atmosphere/scattering.dds"
          hasCloud <- doesFileExist cloudPath
          hasNoise <- doesFileExist noisePath
          hasScat <- doesFileExist scatPath
          when (hasCloud && hasNoise && hasScat) $ do
            cb <- BS.readFile cloudPath
            nb <- BS.readFile noisePath
            sb <- BS.readFile scatPath
            case (decodeDdsBytes cb, decodeDdsBytes nb, decodeDdsBytes sb) of
              (Right cd, Right nd, Right sd) -> do
                assertBool "cloud is 3D" cd.ddIs3D
                assertBool
                  "scattering is 3D 256x128x32"
                  (sd.ddIs3D && sd.ddWidth == 256 && sd.ddHeight == 128 && sd.ddDepth == 32)
                case packCloudAndNoise3dRgba8 cd (Just nd) of
                  Right packed ->
                    BS.length packed @?= fromIntegral (cd.ddWidth * cd.ddHeight * cd.ddDepth * 4)
                  Left err -> assertFailure (show err)
              _ -> assertFailure "failed to decode converted DX10 atmosphere DDS files"
      ]
