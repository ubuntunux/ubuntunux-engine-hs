module Main (main) where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Vector.Unboxed qualified as VU
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math
  ( Vec3 (..)
  , mat4Determinant
  , mat4FromTranslation
  , mat4Inverse
  , mat4Mul
  , mat4ToColList
  , quatIdentity
  )
import Ubx.Core.Schema

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-core-schema"
      [ testCase "core schema dump produces 12 schemas" $
          Map.size dumpCoreSchemas @?= 12
      , testCase "additive-only parser ignores unknown JSON keys" $ do
          let raw =
                "{\"schema_version\":1,\"layer_id\":\"test_game\",\"kind\":\"game\",\"mounts\":[{\"prefix\":\"assets\",\"dir\":\"assets\"}],\"__future_field__\":123}"
          case eitherDecodeStrict' @AssetLayerManifest raw of
            Left err -> assertFailure err
            Right m -> validateLayerManifest m @?= Right ()
      , testCase "shader reflect rejects push constant > 128 bytes" $ do
          let art =
                ShaderReflectArtifact
                  1
                  "bad/shader"
                  "slang"
                  "vertex"
                  "vs_main"
                  "bad.spv"
                  "0000"
                  1
                  (ShaderReflectData "vs_main" "Vertex" 144 [] [] [])
          case validateShaderArtifact art (BS.pack [0x03, 0x02, 0x23, 0x07]) of
            Left _ -> pure ()
            Right () -> assertFailure "expected push constant > 128B rejection"
      , testCase "hfield bilinear sample respects hole mask" $ do
          let hf =
                HeightField
                  3
                  3
                  1.0
                  0.0
                  0.0
                  (VU.fromList [0, 1, 2, 1, 2, 3, 2, 3, 4])
                  (VU.fromList [False, False, True, False, False, False, False, False, False])
          sampleHeightBilinear hf 0.5 0.5 @?= Just 1.0
          sampleHeightBilinear hf 1.5 0.5 @?= Nothing
      , testCase "AssetDocs parsers decode scene, matinst, model, and fx JSON" $ do
          let scRaw =
                "{\"scene_id\":\"ep01\",\"hfield_path\":\"ep01.hfield\",\"actors\":[{\"id\":\"t1\",\"mesh_path\":\"m.gltf\",\"transform\":[1,2,3]}],\"lights\":[{\"name\":\"sun\",\"intensity\":1.5}]}"
              matRaw =
                "{\"shader\":\"static_pbr\",\"albedo_texture\":\"a.dds\",\"base_color_factor\":[0.8,0.2,0.1,1.0],\"roughness\":0.4,\"metallic\":0.5}"
              mdlRaw =
                "{\"name\":\"tyranno\",\"mesh_path\":\"t.gltf\",\"material_slots\":[{\"material_path\":\"m.matinst\"}],\"sockets\":[{\"name\":\"hand_r\",\"bone\":\"hand_r\",\"offset\":[0.2,0.3,0.4]}]}"
              fxRaw =
                "{\"fx_id\":\"pyro\",\"emitter\":{\"rate_per_sec\":12,\"burst_count\":24,\"lifetime_sec\":1.1,\"emissive_intensity\":2.8,\"audio_bank_ref\":\"p.bank\"}}"
          case parseSceneDoc scRaw of
            Left e -> assertFailure (show e)
            Right s -> length s.sdActors @?= 1
          case parseMaterialInstanceDoc matRaw of
            Left e -> assertFailure (show e)
            Right m -> m.midRoughness @?= 0.4
          case parseModelDoc mdlRaw of
            Left e -> assertFailure (show e)
            Right d -> length d.mdSockets @?= 1
          case parseFxDoc fxRaw of
            Left e -> assertFailure (show e)
            Right f -> f.fdEmitter.fedBurstCount @?= 24
      , testCase "parseDdsDx10 preserves non-empty pixel payload after 148-byte header" $ do
          let hdr = "DDS " <> BS.replicate 144 0
              payload = BS.pack [1, 2, 3, 4, 5, 6, 7, 8]
          case parseDdsDx10 (hdr <> payload) of
            Left e -> assertFailure (show e)
            Right img -> img.ddsPayload @?= payload
      , testCase "AnimSidecarDto parses markers and evaluateRestSkinMatrices recovers identity" $ do
          let scRaw =
                "{\"clip_id\":\"attack_heavy\",\"fps\":60,\"looping\":false,\"root_bone\":\"root\",\"markers\":[{\"name\":\"hit\",\"tag\":\"hit\",\"time_sec\":0.2,\"duration_sec\":0.2},{\"name\":\"whoosh\",\"tag\":\"sfx\",\"time_sec\":0.16}]}"
          case parseAnimSidecarDto scRaw of
            Left e -> assertFailure (show e)
            Right sc -> do
              sc.asdClipId @?= Just "attack_heavy"
              length sc.asdMarkers @?= 2
              map (.aemDurationSec) sc.asdMarkers @?= [0.2, 0.0]
          let wRoot = mat4FromTranslation (Vec3 0 1 0)
              wChild = mat4Mul wRoot (mat4FromTranslation (Vec3 0.5 0.25 0))
          case (mat4Inverse wRoot, mat4Inverse wChild) of
            (Just ibmRoot, Just ibmChild) -> do
              let skel =
                    SkeletonData
                      2
                      "test_skel"
                      [ BoneDefDto "root" Nothing (BoneLocalTrs (Vec3 0 1 0) quatIdentity (Vec3 1 1 1)) ibmRoot False
                      , BoneDefDto
                          "hand_r"
                          (Just 0)
                          (BoneLocalTrs (Vec3 0.5 0.25 0) quatIdentity (Vec3 1 1 1))
                          ibmChild
                          True
                      ]
                  (_, skins) = evaluateRestSkinMatrices skel
              mapM_
                ( \m -> do
                    assertBool "det ~ 1" (abs (mat4Determinant m - 1.0) < 1e-4)
                    assertBool
                      "skin ~ I"
                      ( all
                          (< 1e-4)
                          (zipWith (\a b -> abs (a - b)) (mat4ToColList m) (mat4ToColList (mat4FromTranslation (Vec3 0 0 0))))
                      )
                )
                skins
            _ -> assertFailure "expected invertible test bone matrices"
      ]
