module Main (main) where

import Data.Set qualified as Set
import Data.Vector.Storable qualified as VS
import Data.Word (Word8)
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math (Transform (..), Vec3 (..), Vec4 (..), v3Zero)
import Ubx.Render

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
      ]
