-- | Pure GPU uniform/SSBO builders for the unified `StoneAge Ultra` `FullGraphicsRuntime`.
module Ubx.Render.Vk.FullGfxUniforms
  ( buildFrameUniform
  , buildCullCameraUbo
  , buildClusterCameraUbo
  , buildUltraLightingUbo
  , buildFroxelUltraUbo
  , buildFogLights
  , buildSkyCompositeUniform
  , buildInstanceDataList
  , buildMaterialDataList
  , partitionShowcaseDraws
  , extractDpsmLights
  , projectSunUv
  , archetypeFlagsOf
  )
where

import Data.Bits (unsafeShiftL)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32)
import Foreign.Storable ()
import GHC.Float (castFloatToWord32)
import Ubx.Core.Math
  ( Mat4
  , Vec2 (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4Identity
  , mat4MulVec4
  , safeNormalize
  )
import Ubx.Render.Passes.DeferredLight (LightDataGpu (..))
import Ubx.Render.Passes.ShadowCsm (TexelSnappedCsmCascades (..))
import Ubx.Render.UltraOptions (PointLightShadowMode (..), UltraRenderOptions (..))
import Ubx.Render.UltraShowcase (ShowcaseDrawItem (..), ShowcaseFrameInputs (..), ShowcaseMeshKind)
import Ubx.Render.Vk.Arena (MeshArenaSlice (..))
import Ubx.Render.Vk.Bindless
  ( GlobalFrameUniform (..)
  , InstanceDataGpu (..)
  , MaterialDataGpu (..)
  )
import Ubx.Render.Vk.EnvSceneSetup (FogLightGpu (..), SkyCompositeUniform (..))
import Ubx.Render.Vk.FullGfxTypes
  ( ClusterCameraUbo (..)
  , CullCameraUbo (..)
  , FroxelUltraUbo (..)
  , UltraLightingUbo (..)
  )

b2u :: Bool -> Word32
b2u True = 1
b2u False = 0

take4Vec4 :: [Vec4] -> (Vec4, Vec4, Vec4, Vec4)
take4Vec4 xs = case xs <> repeat (Vec4 0 0 0 1) of
  (a : b : c : d : _) -> (a, b, c, d)
  _ -> (Vec4 0 0 0 1, Vec4 0 0 0 1, Vec4 0 0 0 1, Vec4 0 0 0 1)

take4Mat4 :: [Mat4] -> (Mat4, Mat4, Mat4, Mat4)
take4Mat4 xs = case xs <> repeat mat4Identity of
  (a : b : c : d : _) -> (a, b, c, d)
  _ -> (mat4Identity, mat4Identity, mat4Identity, mat4Identity)

take4Float :: [Float] -> Vec4
take4Float xs = case xs <> repeat 140.0 of
  (a : b : c : d : _) -> Vec4 a b c d
  _ -> Vec4 14 36 78 140

archetypeFlagsOf :: Text -> Word32
archetypeFlagsOf "skinned" = 1
archetypeFlagsOf "triplanar" = 2
archetypeFlagsOf "landscape" = 3
archetypeFlagsOf "foliage" = 4
archetypeFlagsOf "face" = 5
archetypeFlagsOf "water" = 6
archetypeFlagsOf "stylized_fx" = 7
archetypeFlagsOf _ = 0

-- | Places `"standard"` draws strictly first (`0 .. stdCount - 1`) so `hiz_cull_compact_ultra`
-- compacts indirect commands solely for standard opaque geometry.
partitionShowcaseDraws :: [ShowcaseDrawItem] -> ([ShowcaseDrawItem], [ShowcaseDrawItem])
partitionShowcaseDraws = partition (\d -> d.sdiArchetype == "standard")

extractDpsmLights :: ShowcaseFrameInputs -> [Vec4]
extractDpsmLights fi =
  take 4 [l.ldgPositionRadius | l <- fi.sfiLights]

projectSunUv :: ShowcaseFrameInputs -> Vec2
projectSunUv fi =
  let s = safeNormalize fi.sfiSunDir
      clip = mat4MulVec4 fi.sfiViewProjCamRel (Vec4 (s.v3x * 80.0) (s.v3y * 80.0) (s.v3z * 80.0) 1.0)
   in if clip.v4w <= 1e-4
        then Vec2 0.72 0.24
        else
          Vec2
            (max 0.05 (min 0.95 ((clip.v4x / clip.v4w) * 0.5 + 0.5)))
            (max 0.05 (min 0.95 ((clip.v4y / clip.v4w) * 0.5 + 0.5)))

buildFrameUniform :: ShowcaseFrameInputs -> Word32 -> Word32 -> GlobalFrameUniform
buildFrameUniform fi intW intH =
  let (jx, jy) = fi.sfiJitterCurr
      (pjx, pjy) = fi.sfiJitterPrev
      iw = fromIntegral (max 1 intW) :: Float
      ih = fromIntegral (max 1 intH) :: Float
   in GlobalFrameUniform
        { gfuViewProjCamRel = fi.sfiViewProjCamRel
        , gfuPrevViewProjCamRel = fi.sfiPrevViewProjCamRel
        , gfuViewCamRel = fi.sfiViewCamRel
        , gfuSunDirIntensity = Vec4 fi.sfiSunDir.v3x fi.sfiSunDir.v3y fi.sfiSunDir.v3z 2.85
        , gfuCameraWorldPosTime =
            Vec4 fi.sfiCamWorldPos.v3x fi.sfiCamWorldPos.v3y fi.sfiCamWorldPos.v3z fi.sfiTimeSec
        , gfuJitterCurrPrev = Vec4 jx jy pjx pjy
        , gfuWindDirStrength = Vec4 0.85 0.0 0.52 0.45
        , gfuScreenSizeInv = Vec4 iw ih (1.0 / iw) (1.0 / ih)
        }

buildCullCameraUbo :: ShowcaseFrameInputs -> CullCameraUbo
buildCullCameraUbo fi =
  CullCameraUbo
    { ccuPrevViewProj = fi.sfiPrevViewProjCamRel
    , ccuFrustumPlanes = fi.sfiFrustumPlanes
    }

buildClusterCameraUbo :: ShowcaseFrameInputs -> Word32 -> Word32 -> ClusterCameraUbo
buildClusterCameraUbo fi intW intH =
  ClusterCameraUbo
    { cluViewCamRel = fi.sfiViewCamRel
    , cluInvProj = fi.sfiInvProj
    , cluScreenNearFar = Vec4 (fromIntegral (max 1 intW)) (fromIntegral (max 1 intH)) 0.2 140.0
    , cluDimsLights = (16, 9, 16, fromIntegral (min 64 (length fi.sfiLights)))
    }

buildUltraLightingUbo ::
  ShowcaseFrameInputs ->
  TexelSnappedCsmCascades ->
  Word32 ->
  Word32 ->
  UltraLightingUbo
buildUltraLightingUbo fi csm intW intH =
  let opts = fi.sfiOptions
      iw = fromIntegral (max 1 intW) :: Float
      ih = fromIntegral (max 1 intH) :: Float
      dpsmCount =
        if opts.uroPointShadowMode == PointShadowDpsm
          then fromIntegral (min 4 (length fi.sfiLights))
          else 0
      aoW = if opts.uroEnableGtao then 1.0 else 0.0
      ssrW = if opts.uroEnableSsr then 1.0 else 0.0
      ssgiW = if opts.uroEnableSsgi then 1.0 else 0.0
   in UltraLightingUbo
        { uluViewProj = fi.sfiViewProjCamRel
        , uluInvViewProj = fi.sfiInvViewProjCamRel
        , uluViewCamRel = fi.sfiViewCamRel
        , uluCsmVp = take4Mat4 csm.tsccCascadeMatrices
        , uluCsmSplitsM = take4Float csm.tsccSplitDepthsM
        , uluCsmTexelSizes = take4Float csm.tsccWorldTexelSizes
        , uluDpsmPosRad = take4Vec4 (extractDpsmLights fi)
        , uluSunDirIntensity = Vec4 fi.sfiSunDir.v3x fi.sfiSunDir.v3y fi.sfiSunDir.v3z 2.65
        , uluSunColorExposure = Vec4 1.25 1.18 1.06 1.0
        , uluMoonDirIntensity = Vec4 fi.sfiMoonDir.v3x fi.sfiMoonDir.v3y fi.sfiMoonDir.v3z 0.22
        , uluMoonColorIbl = Vec4 0.45 0.58 0.88 0.45
        , uluScreenSizeInv = Vec4 iw ih (1.0 / iw) (1.0 / ih)
        , uluGiFlags = Vec4 aoW ssrW ssgiW 1.4
        , uluFlags0 =
            ( opts.uroCsmCascades
            , b2u opts.uroEnablePcss
            , b2u opts.uroEnableContactShadow
            , dpsmCount
            )
        , uluFlags1 =
            ( b2u opts.uroEnableHalfLambert
            , b2u opts.uroEnableShadowTint
            , b2u opts.uroEnableRimLight
            , b2u opts.uroEnableFoliageSss
            )
        , uluClusterInfo = (16, 9, 16, fromIntegral (min 64 (length fi.sfiLights)))
        , uluNearFarPad = Vec4 0.2 140.0 0.0 0.0
        }

buildFroxelUltraUbo ::
  ShowcaseFrameInputs ->
  TexelSnappedCsmCascades ->
  Bool ->
  FroxelUltraUbo
buildFroxelUltraUbo fi csm hasHistory =
  let opts = fi.sfiOptions
      fogOn = opts.uroEnableVolumetricFog && opts.uroEnableHeightFog && opts.uroFogDensity > 0.0005
      dpsmCount =
        if opts.uroPointShadowMode == PointShadowDpsm
          then fromIntegral (min 4 (length fi.sfiLights))
          else 0
   in FroxelUltraUbo
        { fuuInvViewProj = fi.sfiInvViewProjCamRel
        , fuuPrevViewProj = fi.sfiPrevViewProjCamRel
        , fuuCsmVp = take4Mat4 csm.tsccCascadeMatrices
        , fuuCsmSplitsM = take4Float csm.tsccSplitDepthsM
        , fuuDpsmPosRad = take4Vec4 (extractDpsmLights fi)
        , fuuSunDirDensity =
            Vec4 fi.sfiSunDir.v3x fi.sfiSunDir.v3y fi.sfiSunDir.v3z opts.uroFogDensity
        , fuuSunColorG = Vec4 1.25 1.18 1.06 0.65
        , fuuMoonDirTemporal = Vec4 fi.sfiMoonDir.v3x fi.sfiMoonDir.v3y fi.sfiMoonDir.v3z 0.35
        , fuuFogParams = Vec4 1.0 160.0 fi.sfiTimeSec (if fogOn then 1.0 else 0.0)
        , fuuCounts =
            ( fromIntegral (min 32 (length fi.sfiLights))
            , opts.uroCsmCascades
            , dpsmCount
            , b2u hasHistory
            )
        }

buildFogLights :: ShowcaseFrameInputs -> [FogLightGpu]
buildFogLights fi =
  [FogLightGpu l.ldgPositionRadius l.ldgColorIntensity | l <- take 32 fi.sfiLights]

buildSkyCompositeUniform :: ShowcaseFrameInputs -> Word32 -> Word32 -> SkyCompositeUniform
buildSkyCompositeUniform fi intW intH =
  let opts = fi.sfiOptions
      iw = fromIntegral (max 1 intW) :: Float
      ih = fromIntegral (max 1 intH) :: Float
      clouds = if opts.uroEnableClouds then opts.uroCloudCoverage else 0.0
      fogOn = if opts.uroEnableVolumetricFog then 1.0 else 0.0
   in SkyCompositeUniform
        { scuInvViewProjCamRel = fi.sfiInvViewProjCamRel
        , scuSunDirIntensity = Vec4 fi.sfiSunDir.v3x fi.sfiSunDir.v3y fi.sfiSunDir.v3z 1.45
        , scuMoonDirIntensity = Vec4 fi.sfiMoonDir.v3x fi.sfiMoonDir.v3y fi.sfiMoonDir.v3z 0.35
        , scuSkyParams = Vec4 clouds opts.uroExposure fi.sfiTimeSec fogOn
        , scuScreenSizeInv = Vec4 iw ih (1.0 / iw) (1.0 / ih)
        , scuCameraParams = Vec4 0.2 200000.0 0.0020 0.76
        }

buildInstanceDataList ::
  Map ShowcaseMeshKind MeshArenaSlice -> [ShowcaseDrawItem] -> [InstanceDataGpu]
buildInstanceDataList meshMap draws =
  [ let (ic, fi0, vOff) = case Map.lookup d.sdiMesh meshMap of
          Just sl -> (sl.masIndexCount, sl.masFirstIndex, fromIntegral sl.masVertexOffset :: Word32)
          Nothing -> (0, 0, 0)
        arch = archetypeFlagsOf d.sdiArchetype
        packed = (arch `unsafeShiftL` 16) + i
     in InstanceDataGpu
          { idgCameraRelativeModel = d.sdiModel
          , idgPrevCameraRelativeModel = d.sdiPrevModel
          , idgBoundsCenterRadius = d.sdiCenterRadius
          , idgMeshMaterialSkin = (d.sdiMaterialIndex, d.sdiSkinOffset, 0, 0)
          , idgDrawCmdTemplate = (ic, fi0, vOff, packed)
          }
  | (i, d) <- zip [0 :: Word32 ..] draws
  ]

buildMaterialDataList :: [(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)] -> [MaterialDataGpu]
buildMaterialDataList mats =
  [ MaterialDataGpu
      { mdgBaseColorFactor = baseC
      , mdgEmissiveFactorIntensity = emC
      , mdgPbrShading = pbrS
      , mdgTextures0 = (roundToW tx.v4x, roundToW tx.v4y, roundToW tx.v4z, roundToW tx.v4w)
      , mdgTextures1 = (0, 0, 0, 0)
      , mdgSurfaceParams0 = sp0
      , mdgSurfaceParams1 = Vec4 0.0 0.0 1.0 1.0
      , mdgExtraParams = ex
      }
  | (baseC, emC, pbrS, tx, sp0, ex) <- mats
  ]
 where
  roundToW x = fromIntegral (max (0 :: Int) (round x)) :: Word32
  _ = castFloatToWord32
