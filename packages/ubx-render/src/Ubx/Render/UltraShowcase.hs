-- | Pure deterministic `StoneAge Ultra` showcase scene director (`IO 0%`, zero game logic).
-- Frames every Ultra feature simultaneously: CSM PCSS, Contact Shadow, 4-Light DPSM,
-- Hi-Z occlusion culling, 2D IFFT Ocean + Caustics + Waterfall, Bruneton Sky + Clouds +
-- Froxel Fog, GTAO + SSR + SSGI, Decals, Skinned velocity/MotionBlur/TAA+RCAS, Bloom,
-- God-Rays, DoF, Foliage SSS, Character Face, GPU particles, DebugWire & Korean HUD.
module Ubx.Render.UltraShowcase
  ( ShowcaseInput (..)
  , emptyShowcaseInput
  , ShowcaseDirectorState (..)
  , ShowcaseMeshKind (..)
  , ShowcaseDrawItem (..)
  , ShowcaseFrameInputs (..)
  , initialShowcaseState
  , stepShowcaseDirector
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Ubx.Core.Math
  ( Mat4 (..)
  , Vec3 (..)
  , Vec4 (..)
  , lookAtLh
  , makeRotationMatrixYzx
  , mat4FromScale
  , mat4FromTranslation
  , mat4Identity
  , mat4Inverse
  , mat4Mul
  , perspectiveLhReverseZVk
  , safeNormalize
  , v3Add
  , v3Cross
  , v3Scale
  , v3Sub
  )
import Ubx.Render.Passes.DeferredLight (DeferredDecalGpu, LightDataGpu (..), axisAlignedDecal)
import Ubx.Render.UltraOptions
  ( PointLightShadowMode (..)
  , StylizedPostMode (..)
  , ToneMappingMode (..)
  , UltraRenderOptions (..)
  , debugAovName
  , nextDebugAovTarget
  , stoneAgeUltraDefaults
  )

data ShowcaseMeshKind
  = SmUnitCube
  | SmTerrainGrid
  | SmOceanPlane
  | SmWaterfallRibbon
  | SmTyranno
  | SmBargas
  | SmSphere
  | SmFoliageQuad
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data ShowcaseDrawItem = ShowcaseDrawItem
  { sdiMesh :: !ShowcaseMeshKind
  , sdiArchetype :: !Text
  , sdiModel :: !Mat4
  , sdiPrevModel :: !Mat4
  , sdiCenterRadius :: !Vec4
  , sdiMaterialIndex :: !Word32
  , sdiSkinOffset :: !Word32
  , sdiCastShadow :: !Bool
  }
  deriving stock (Eq, Show)

data ShowcaseInput = ShowcaseInput
  { siMoveForward :: !Float
  , siMoveRight :: !Float
  , siMoveUp :: !Float
  , siYawDelta :: !Float
  , siPitchDelta :: !Float
  , siTogglePause :: !Bool
  , siCycleAov :: !Bool
  , siCycleStylized :: !Bool
  , siToggleDualRes :: !Bool
  , siToggleToneMap :: !Bool
  , siToggleHud :: !Bool
  , siToggleDebugWire :: !Bool
  , siUpdateOptions :: !(Maybe (UltraRenderOptions -> UltraRenderOptions))
  }

emptyShowcaseInput :: ShowcaseInput
emptyShowcaseInput =
  ShowcaseInput 0 0 0 0 0 False False False False False False False Nothing

data ShowcaseDirectorState = ShowcaseDirectorState
  { sdsCameraPos :: !Vec3
  , sdsCameraYaw :: !Float
  , sdsCameraPitch :: !Float
  , sdsPrevViewProjCamRel :: !Mat4
  , sdsTimeSec :: !Float
  , sdsFrameIndex :: !Word32
  , sdsPaused :: !Bool
  , sdsOptions :: !UltraRenderOptions
  , sdsPrevBoneAngle :: !Float
  }
  deriving stock (Eq, Show)

data ShowcaseFrameInputs = ShowcaseFrameInputs
  { sfiViewCamRel :: !Mat4
  , sfiProjRevZ :: !Mat4
  , sfiInvProj :: !Mat4
  , sfiViewProjCamRel :: !Mat4
  , sfiInvViewProjCamRel :: !Mat4
  , sfiPrevViewProjCamRel :: !Mat4
  , sfiFrustumPlanes :: !(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
  , sfiCamWorldPos :: !Vec3
  , sfiCamRight :: !Vec3
  , sfiCamUp :: !Vec3
  , sfiSunDir :: !Vec3
  , sfiMoonDir :: !Vec3
  , sfiJitterCurr :: !(Float, Float)
  , sfiJitterPrev :: !(Float, Float)
  , sfiSkyBlendRatio :: !Float
  , sfiDraws :: ![ShowcaseDrawItem]
  , sfiMaterials :: ![(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)]
  , sfiCurrBones :: ![Mat4]
  , sfiPrevBones :: ![Mat4]
  , sfiDecals :: ![DeferredDecalGpu]
  , sfiLights :: ![LightDataGpu]
  , sfiWireSegments :: ![(Vec3, Vec3, Vec4)]
  , sfiHudLines :: ![Text]
  , sfiTimeSec :: !Float
  , sfiFrameIndex :: !Word32
  , sfiOptions :: !UltraRenderOptions
  }
  deriving stock (Eq, Show)

initialShowcaseState :: ShowcaseDirectorState
initialShowcaseState =
  ShowcaseDirectorState
    { sdsCameraPos = Vec3 0.0 4.6 (-13.5)
    , sdsCameraYaw = 0.0
    , sdsCameraPitch = -0.14
    , sdsPrevViewProjCamRel = mat4Identity
    , sdsTimeSec = 0.0
    , sdsFrameIndex = 0
    , sdsPaused = False
    , sdsOptions = stoneAgeUltraDefaults
    , sdsPrevBoneAngle = 0.0
    }

halton :: Int -> Int -> Float
halton base = go 1.0 0.0
 where
  go f r i
    | i <= 0 = r
    | otherwise =
        let f' = f / fromIntegral base
            r' = r + f' * fromIntegral (i `mod` base)
         in go f' r' (i `div` base)

trsMat :: Vec3 -> Vec3 -> Float -> Mat4
trsMat pos sc yaw =
  mat4Mul (mat4FromTranslation pos) (mat4Mul (makeRotationMatrixYzx 0.0 yaw 0.0) (mat4FromScale sc))

camRelModel :: Vec3 -> Vec3 -> Vec3 -> Float -> (Mat4, Vec4)
camRelModel camPos worldPos sc yaw =
  let rel = v3Sub worldPos camPos
      rad = max sc.v3x (max sc.v3y sc.v3z) * 0.92
      center = v3Add rel (Vec3 0.0 (sc.v3y * 0.5) 0.0)
   in (trsMat rel sc yaw, Vec4 center.v3x center.v3y center.v3z rad)

extractPlanes :: Mat4 -> (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
extractPlanes (Mat4 c0 c1 c2 c3) =
  let row0 = Vec4 c0.v4x c1.v4x c2.v4x c3.v4x
      row1 = Vec4 c0.v4y c1.v4y c2.v4y c3.v4y
      row2 = Vec4 c0.v4z c1.v4z c2.v4z c3.v4z
      row3 = Vec4 c0.v4w c1.v4w c2.v4w c3.v4w
      addV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax + bx) (ay + by) (az + bz) (aw + bw)
      subV (Vec4 ax ay az aw) (Vec4 bx by bz bw) = Vec4 (ax - bx) (ay - by) (az - bz) (aw - bw)
      normP (Vec4 x y z w) =
        let l = sqrt (x * x + y * y + z * z)
         in if l > 1e-6 then Vec4 (x / l) (y / l) (z / l) (w / l) else Vec4 0 1 0 0
   in ( normP (addV row3 row0)
      , normP (subV row3 row0)
      , normP (addV row3 row1)
      , normP (subV row3 row1)
      , normP row2
      , normP (subV row3 row2)
      )

cycleStylized :: StylizedPostMode -> StylizedPostMode
cycleStylized m = if m == maxBound then minBound else succ m

buildBones :: Float -> [Mat4]
buildBones ang =
  let root = mat4Identity
      torso = makeRotationMatrixYzx (sin ang * 0.14) (ang * 0.35) (cos ang * 0.10)
      armL =
        mat4Mul
          (mat4FromTranslation (Vec3 0 (sin ang * 0.08) 0))
          (makeRotationMatrixYzx (sin (ang * 1.4) * 0.45) 0 (cos ang * 0.25))
      armR =
        mat4Mul
          (mat4FromTranslation (Vec3 0 (cos ang * 0.08) 0))
          (makeRotationMatrixYzx (cos (ang * 1.4) * 0.45) 0 (-(sin ang * 0.25)))
      bargasSet =
        [ mat4Identity
        , makeRotationMatrixYzx (cos ang * 0.12) (-(ang * 0.22)) 0
        , makeRotationMatrixYzx (sin (ang * 1.2) * 0.38) 0 0.15
        , makeRotationMatrixYzx (-(sin (ang * 1.2) * 0.38)) 0 (-0.15)
        ]
   in [mat4Identity] <> [root, torso, armL, armR] <> bargasSet

buildMaterials :: UltraRenderOptions -> [(Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)]
buildMaterials opts =
  let em0 = Vec4 0 0 0 0
      sp0 = Vec4 1.0 0.0 0.25 0.0
      ex0 = Vec4 0.0 0.0 0.0 0.0
      tStone = Vec4 3 1 2 0
      tMetal = Vec4 4 1 2 0
      tLeaf = Vec4 5 1 2 0
      tWhite = Vec4 0 1 2 0
      caustics = if opts.uroEnableOceanCaustics then 1.45 else 0.0
      oceanOn = if opts.uroEnableOceanIfft then 1.0 else 0.65
   in [ -- 0: Architectural stone (pillars, occluder wall, shadows)
        (Vec4 0.78 0.76 0.72 1.0, em0, Vec4 0.78 0.04 1.0 0.0, tStone, sp0, ex0)
      , -- 1: Reflective metallic deck (SSR + Split-Sum IBL)
        (Vec4 0.86 0.90 0.96 1.0, em0, Vec4 0.07 0.92 1.0 0.0, tMetal, sp0, ex0)
      , -- 2: Sunlit crimson/orange bounce wall (SSGI color bleeding)
        (Vec4 0.95 0.28 0.08 1.0, Vec4 0.95 0.26 0.08 0.45, Vec4 0.62 0.05 1.0 0.0, tWhite, sp0, ex0)
      , -- 3: HDR emissive beacon crystal (Karis Bloom)
        (Vec4 1.0 0.85 0.45 1.0, Vec4 1.0 0.68 0.25 4.8, Vec4 0.18 0.10 1.0 4.0, tWhite, sp0, ex0)
      , -- 4: Tyranno Lancer hero armor (skinned)
        (Vec4 0.88 0.22 0.18 1.0, Vec4 0.25 0.85 1.0 0.35, Vec4 0.26 0.72 1.0 0.0, tMetal, sp0, ex0)
      , -- 5: Kaiju Bargas armor (skinned)
        (Vec4 0.36 0.42 0.56 1.0, Vec4 0.95 0.32 0.12 0.28, Vec4 0.52 0.35 1.0 0.0, tStone, sp0, ex0)
      , -- 6: Shoreline terrain & seabed (landscape, morph_k=0.0 so tangent.w is ignored)
        (Vec4 0.62 0.56 0.42 1.0, em0, Vec4 0.86 0.02 1.0 0.0, tStone, Vec4 0.0 0.0 0.25 0.0, ex0)
      , -- 7: Cliff rock (triplanar)
        (Vec4 0.52 0.48 0.44 1.0, em0, Vec4 0.88 0.02 1.0 0.0, tStone, Vec4 0.45 0.0 0.25 0.0, ex0)
      , -- 8: Foliage canopy (wind + SSS)
        (Vec4 0.30 0.68 0.24 1.0, em0, Vec4 0.68 0.02 1.0 2.0, tLeaf, sp0, ex0)
      , -- 9: Character face shader orb (subsurface wrap)
        (Vec4 0.94 0.78 0.68 1.0, em0, Vec4 0.42 0.05 1.0 1.0, tWhite, sp0, ex0)
      , -- 10: Ultra IFFT Ocean surface

        ( Vec4 0.16 0.64 0.76 0.88
        , em0
        , Vec4 0.12 0.10 1.0 0.0
        , tWhite
        , Vec4 1.0 0.0 0.52 1.15
        , Vec4 caustics oceanOn 0.0 0.0
        )
      , -- 11: Cliffside Waterfall ribbon

        ( Vec4 0.65 0.86 0.98 0.86
        , em0
        , Vec4 0.18 0.04 1.0 0.0
        , tWhite
        , Vec4 1.4 1.0 0.42 1.0
        , Vec4 0.0 1.0 0.0 0.0
        )
      , -- 12: Stylized plasma FX ribbon
        (Vec4 0.32 0.85 1.0 0.75, Vec4 0.28 0.80 1.0 2.2, Vec4 0.2 0.0 1.0 4.0, tWhite, sp0, ex0)
      ]

buildLights :: Float -> [LightDataGpu]
buildLights t =
  let dpsmLights =
        [ LightDataGpu (Vec4 (-2.5) 2.6 (-2.2) 13.5) (Vec4 1.0 0.45 0.18 18.5) (Vec4 0 (-1) 0 0)
        , LightDataGpu (Vec4 3.4 2.8 (-1.0) 13.5) (Vec4 0.22 0.72 1.0 17.5) (Vec4 0 (-1) 0 0)
        , LightDataGpu (Vec4 0.0 3.2 4.8 14.5) (Vec4 1.0 0.86 0.38 14.5) (Vec4 0 (-1) 0 0)
        , LightDataGpu (Vec4 (-5.4) 2.5 1.5 12.5) (Vec4 0.85 0.35 1.0 13.0) (Vec4 0 (-1) 0 0)
        ]
      clusterLights =
        [ let a = fromIntegral i * 0.314 + t * 0.22
              r = 4.5 + fromIntegral (i `mod` 5) * 2.2
              x = cos a * r
              z = 2.0 + sin a * r
              y = 1.6 + fromIntegral (i `mod` 3) * 1.1
              hue = i `mod` 3
              col
                | hue == (0 :: Int) = Vec4 1.0 0.55 0.25 4.2
                | hue == 1 = Vec4 0.25 0.78 1.0 4.2
                | otherwise = Vec4 0.65 1.0 0.45 3.8
           in LightDataGpu (Vec4 x y z 6.5) col (Vec4 0 (-1) 0 0)
        | i <- [0 .. 19 :: Int]
        ]
   in dpsmLights <> clusterLights

stepShowcaseDirector ::
  Float ->
  Word32 ->
  Word32 ->
  ShowcaseInput ->
  ShowcaseDirectorState ->
  (ShowcaseDirectorState, ShowcaseFrameInputs)
stepShowcaseDirector dtRaw dispW dispH inp st =
  let dt = if st.sdsPaused then 0.0 else max 0.0 (min 0.05 dtRaw)
      yaw = st.sdsCameraYaw + inp.siYawDelta
      pitch = max (-1.2) (min 1.1 (st.sdsCameraPitch + inp.siPitchDelta))
      fwd = safeNormalize (Vec3 (sin yaw * cos pitch) (sin pitch) (cos yaw * cos pitch))
      right = safeNormalize (v3Cross (Vec3 0 1 0) fwd)
      up = v3Cross fwd right
      move =
        v3Add
          (v3Scale (inp.siMoveForward * dt * 8.5) fwd)
          (v3Add (v3Scale (inp.siMoveRight * dt * 8.5) right) (Vec3 0 (inp.siMoveUp * dt * 6.0) 0))
      -- Continuous horizontal camera drift ensures rich SceneVelocity for MotionBlur/TAA.
      autoDrift =
        if st.sdsPaused
          then Vec3 0 0 0
          else Vec3 (sin (st.sdsTimeSec * 0.9) * dt * 1.8 + dt * 1.2) 0 (cos (st.sdsTimeSec * 0.6) * dt * 0.4)
      camPos = v3Add (v3Add st.sdsCameraPos move) autoDrift
      opts0 = maybe st.sdsOptions (\f -> f st.sdsOptions) inp.siUpdateOptions
      opts1 = if inp.siCycleAov then opts0 {uroDebugAov = nextDebugAovTarget opts0.uroDebugAov} else opts0
      opts2 =
        if inp.siCycleStylized then opts1 {uroStylizedMode = cycleStylized opts1.uroStylizedMode} else opts1
      opts3 =
        if inp.siToggleDualRes
          then opts2 {uroRenderScale = if opts2.uroRenderScale < 0.99 then 1.0 else 0.67}
          else opts2
      opts4 =
        if inp.siToggleToneMap
          then opts3 {uroToneMapping = if opts3.uroToneMapping == ToneMapAgX then ToneMapAces else ToneMapAgX}
          else opts3
      opts5 = if inp.siToggleHud then opts4 {uroShowHud = not opts4.uroShowHud} else opts4
      opts = if inp.siToggleDebugWire then opts5 {uroShowDebugWire = not opts5.uroShowDebugWire} else opts5
      timeNow = st.sdsTimeSec + dt
      frameIdx = st.sdsFrameIndex + 1
      pausedNow = if inp.siTogglePause then not st.sdsPaused else st.sdsPaused
      aspect = fromIntegral (max 1 dispW) / fromIntegral (max 1 dispH)
      projBase = perspectiveLhReverseZVk aspect 54.0 0.2 140.0
      (jx, jy) =
        if opts.uroEnableTaauRcas
          then
            ( ((halton 2 (fromIntegral (frameIdx `mod` 8 + 1)) - 0.5) / fromIntegral (max 1 dispW)) * 2.0
            , ((halton 3 (fromIntegral (frameIdx `mod` 8 + 1)) - 0.5) / fromIntegral (max 1 dispH)) * 2.0
            )
          else (0.0, 0.0)
      (pjx, pjy) =
        if opts.uroEnableTaauRcas && st.sdsFrameIndex > 0
          then
            ( ((halton 2 (fromIntegral (st.sdsFrameIndex `mod` 8 + 1)) - 0.5) / fromIntegral (max 1 dispW)) * 2.0
            , ((halton 3 (fromIntegral (st.sdsFrameIndex `mod` 8 + 1)) - 0.5) / fromIntegral (max 1 dispH)) * 2.0
            )
          else (0.0, 0.0)
      Mat4 pc0 pc1 pc2 pc3 = projBase
      sunAng :: Float
      proj = Mat4 pc0 pc1 (Vec4 (pc2.v4x + jx) (pc2.v4y + jy) pc2.v4z pc2.v4w) pc3
      invProj = fromMaybe mat4Identity (mat4Inverse proj)
      viewCamRel = lookAtLh (Vec3 0 0 0) fwd (Vec3 0 1 0)
      vp = mat4Mul proj viewCamRel
      invVp = fromMaybe mat4Identity (mat4Inverse vp)
      prevVp = if st.sdsFrameIndex == 0 then vp else st.sdsPrevViewProjCamRel
      sunAng = ((opts.uroTimeOfDayHours - 6.0) / 12.0) * pi
      sunDir = safeNormalize (Vec3 (cos sunAng * 0.48) (sin sunAng) (0.34 + 0.14 * cos sunAng))
      moonDir = safeNormalize (Vec3 (-(sunDir.v3x)) (-(sunDir.v3y)) (-(sunDir.v3z)))

      prevCamPos = if st.sdsFrameIndex == 0 then camPos else st.sdsCameraPos
      mkStd mesh wPos sc yawO pPos matIdx castS =
        let (m, cr) = camRelModel camPos wPos sc yawO
            (pm, _) = camRelModel prevCamPos pPos sc yawO
         in ShowcaseDrawItem mesh "standard" m pm cr matIdx 0 castS
      mkArch arch mesh wPos sc yawO pPos matIdx skinOff castS =
        let (m, cr) = camRelModel camPos wPos sc yawO
            (pm, _) = camRelModel prevCamPos pPos sc yawO
         in ShowcaseDrawItem mesh arch m pm cr matIdx skinOff castS

      heroX = -0.5 + sin (timeNow * 2.4) * 1.35
      heroPrevX = -0.5 + sin (st.sdsTimeSec * 2.4) * 1.35
      spinYaw = timeNow * 0.65
      draws =
        [ -- Leading "standard" draws compacted by GPU Hi-Z cull
          mkStd SmUnitCube (Vec3 (-4.2) 0.0 (-5.2)) (Vec3 1.0 6.2 1.0) 0.0 (Vec3 (-4.2) 0.0 (-5.2)) 0 True
        , mkStd SmUnitCube (Vec3 (-7.2) 0.0 (-3.2)) (Vec3 3.8 5.2 0.9) 0.0 (Vec3 (-7.2) 0.0 (-3.2)) 0 True
        , -- Two small props strictly along camera ray behind monolith center -> Hi-Z culled >= 2!
          mkStd SmUnitCube (Vec3 (-11.0) 1.0 2.8) (Vec3 0.65 0.65 0.65) 0.0 (Vec3 (-11.0) 1.0 2.8) 0 False
        , mkStd SmUnitCube (Vec3 (-12.2) 1.0 4.8) (Vec3 0.65 0.65 0.65) 0.0 (Vec3 (-12.2) 1.0 4.8) 0 False
        , -- Reflective metallic deck (SSR + Split-Sum IBL)
          mkStd
            SmUnitCube
            (Vec3 (-1.2) (-0.1) (-1.5))
            (Vec3 9.0 0.25 8.5)
            0.0
            (Vec3 (-1.2) (-0.1) (-1.5))
            1
            False
        , -- Bright crimson bounce wall (SSGI color bleeding) + grey alcove receiver
          mkStd SmUnitCube (Vec3 (-4.8) 0.0 1.4) (Vec3 0.6 3.8 4.4) 0.0 (Vec3 (-4.8) 0.0 1.4) 2 True
        , mkStd SmUnitCube (Vec3 (-2.8) 0.0 3.2) (Vec3 4.2 3.8 0.6) 0.0 (Vec3 (-2.8) 0.0 3.2) 0 True
        , -- Two HDR emissive beacon towers (Bloom)
          mkStd SmSphere (Vec3 (-1.8) 4.2 (-0.8)) (Vec3 0.62 0.62 0.62) 0.0 (Vec3 (-1.8) 4.2 (-0.8)) 3 False
        , mkStd SmSphere (Vec3 3.6 3.8 2.0) (Vec3 0.58 0.58 0.58) 0.0 (Vec3 3.6 3.8 2.0) 3 False
        , -- Two DPSM shadow-casting pillars beside point lights 0 & 1
          mkStd
            SmUnitCube
            (Vec3 (-3.1) 0.0 (-1.5))
            (Vec3 0.85 3.6 0.85)
            spinYaw
            (Vec3 (-3.1) 0.0 (-1.5))
            0
            True
        , mkStd SmUnitCube (Vec3 2.8 0.0 (-1.2)) (Vec3 0.85 3.8 0.85) (-spinYaw) (Vec3 2.8 0.0 (-1.2)) 0 True
        , -- Glossy metallic IBL/SSR showcase sphere
          mkStd SmSphere (Vec3 0.6 1.55 (-2.6)) (Vec3 0.95 0.95 0.95) 0.0 (Vec3 0.6 1.55 (-2.6)) 1 True
        , -- Specialized G-Buffer archetypes
          mkArch
            "skinned"
            SmTyranno
            (Vec3 heroX 0.25 (-1.6))
            (Vec3 1.35 1.35 1.35)
            0.25
            (Vec3 heroPrevX 0.25 (-1.6))
            4
            1
            True
        , mkArch
            "skinned"
            SmBargas
            (Vec3 2.8 0.25 0.4)
            (Vec3 1.35 1.35 1.35)
            (-0.4)
            (Vec3 2.8 0.25 0.4)
            5
            5
            True
        , mkArch
            "landscape"
            SmTerrainGrid
            (Vec3 0.0 0.0 4.0)
            (Vec3 1.0 1.0 1.0)
            0.0
            (Vec3 0.0 0.0 4.0)
            6
            0
            True
        , mkArch "triplanar" SmUnitCube (Vec3 9.2 0.0 5.5) (Vec3 6.2 6.8 4.4) 0.0 (Vec3 9.2 0.0 5.5) 7 0 True
        , mkArch
            "foliage"
            SmFoliageQuad
            (Vec3 (-2.4) 0.0 4.6)
            (Vec3 1.3 1.4 1.3)
            0.0
            (Vec3 (-2.4) 0.0 4.6)
            8
            0
            True
        , mkArch "foliage" SmFoliageQuad (Vec3 1.6 0.0 5.8) (Vec3 1.4 1.5 1.4) 0.8 (Vec3 1.6 0.0 5.8) 8 0 True
        , mkArch "foliage" SmFoliageQuad (Vec3 5.2 0.0 6.8) (Vec3 1.2 1.3 1.2) 1.5 (Vec3 5.2 0.0 6.8) 8 0 True
        , mkArch
            "face"
            SmSphere
            (Vec3 (-0.6) 2.2 1.6)
            (Vec3 0.65 0.65 0.65)
            0.0
            (Vec3 (-0.6) 2.2 1.6)
            9
            0
            True
        , -- Translucent water (IFFT Ocean + Waterfall) and stylized plasma FX
          mkArch
            "water"
            SmOceanPlane
            (Vec3 6.0 (-0.35) (-1.0))
            (Vec3 1.0 1.0 1.0)
            0.0
            (Vec3 6.0 (-0.35) (-1.0))
            10
            0
            False
        , mkArch
            "water"
            SmWaterfallRibbon
            (Vec3 7.6 0.2 3.0)
            (Vec3 1.0 1.0 1.0)
            (-0.55)
            (Vec3 7.6 0.2 3.0)
            11
            0
            False
        , mkArch
            "stylized_fx"
            SmSphere
            (Vec3 heroX 1.9 0.4)
            (Vec3 1.6 0.22 1.6)
            spinYaw
            (Vec3 heroPrevX 1.9 0.4)
            12
            0
            False
        ]
      decals =
        [ axisAlignedDecal
            (0.0 - camPos.v3x, 0.2 - camPos.v3y, -1.5 - camPos.v3z)
            (2.2, 1.2, 2.2)
            (0.14, 0.10, 0.08)
            0.88
            0.92
            0.05
            0
            0.2
        , axisAlignedDecal
            (2.0 - camPos.v3x, 0.2 - camPos.v3y, -2.5 - camPos.v3z)
            (1.6, 1.2, 1.6)
            (0.95, 0.42, 0.12)
            0.72
            0.45
            0.10
            1
            0.2
        ]
      boneAng = timeNow * 1.9
      seg a b c = (v3Sub a camPos, v3Sub b camPos, c)
      yBox = Vec4 1.0 0.82 0.18 1.0
      p0 = Vec3 (heroX - 1.1) 0.2 (-1.0)
      p1 = Vec3 (heroX + 1.1) 0.2 (-1.0)
      p2 = Vec3 (heroX - 1.1) 3.4 (-1.0)
      p3 = Vec3 (heroX + 1.1) 3.4 (-1.0)
      wires =
        [ seg (Vec3 (-3.0) 0.25 0.0) (Vec3 3.0 0.25 0.0) (Vec4 1.0 0.25 0.25 1.0)
        , seg (Vec3 0.0 0.25 0.0) (Vec3 0.0 3.8 0.0) (Vec4 0.25 1.0 0.35 1.0)
        , seg (Vec3 0.0 0.25 (-3.0)) (Vec3 0.0 0.25 3.0) (Vec4 0.25 0.55 1.0 1.0)
        , seg p0 p1 yBox
        , seg p2 p3 yBox
        , seg p0 p2 yBox
        , seg p1 p3 yBox
        ]
      tmLabel = case opts.uroToneMapping of ToneMapAgX -> "AgX"; ToneMapAces -> "ACES"
      pmLabel = case opts.uroStylizedMode of
        PostClean3D -> "클린"
        PostTokusatsuFilm -> "필름"
        PostStylizedOutline -> "외곽선"
        PostRetro16Bit -> "레트로"
      shLabel = if opts.uroPointShadowMode == PointShadowDpsm then "DPSM" else "OFF"
      hudLines =
        [ "StoneAge Ultra 렌더러 프리셋 | 다이노 랜서 V 쇼케이스"
        , T.pack $
            unwords
              [ "CSM=" <> show opts.uroCsmCascades
              , "PCSS=" <> show opts.uroEnablePcss
              , shLabel
              , "Scale=" <> show opts.uroRenderScale
              ]
        , T.pack ("Tone=" <> tmLabel <> " Post=" <> pmLabel <> " AOV=" <> debugAovName opts.uroDebugAov)
        , T.pack ("WASD/QE 이동 | F1~F5 모드 | 1~0 옵션 | paused=" <> show pausedNow)
        ]
      nextState =
        ShowcaseDirectorState
          { sdsCameraPos = camPos
          , sdsCameraYaw = yaw
          , sdsCameraPitch = pitch
          , sdsPrevViewProjCamRel = vp
          , sdsTimeSec = timeNow
          , sdsFrameIndex = frameIdx
          , sdsPaused = pausedNow
          , sdsOptions = opts
          , sdsPrevBoneAngle = boneAng
          }
      relLight l =
        let p = l.ldgPositionRadius
         in LightDataGpu
              (Vec4 (p.v4x - camPos.v3x) (p.v4y - camPos.v3y) (p.v4z - camPos.v3z) p.v4w)
              l.ldgColorIntensity
              l.ldgDirType
      frameInputs =
        ShowcaseFrameInputs
          { sfiViewCamRel = viewCamRel
          , sfiProjRevZ = proj
          , sfiInvProj = invProj
          , sfiViewProjCamRel = vp
          , sfiInvViewProjCamRel = invVp
          , sfiPrevViewProjCamRel = prevVp
          , sfiFrustumPlanes = extractPlanes vp
          , sfiCamWorldPos = camPos
          , sfiCamRight = right
          , sfiCamUp = up
          , sfiSunDir = sunDir
          , sfiMoonDir = moonDir
          , sfiJitterCurr = (jx, jy)
          , sfiJitterPrev = (pjx, pjy)
          , sfiSkyBlendRatio = 0.5 + 0.5 * sin (timeNow * 0.15)
          , sfiDraws = draws
          , sfiMaterials = buildMaterials opts
          , sfiCurrBones = buildBones boneAng
          , sfiPrevBones = buildBones st.sdsPrevBoneAngle
          , sfiDecals = decals
          , sfiLights = map relLight (buildLights timeNow)
          , sfiWireSegments = wires
          , sfiHudLines = hudLines
          , sfiTimeSec = timeNow
          , sfiFrameIndex = frameIdx
          , sfiOptions = opts
          }
   in (nextState, frameInputs)
