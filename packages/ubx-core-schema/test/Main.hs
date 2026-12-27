module Main (main) where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Vector.Unboxed qualified as VU
import Test.Tasty
import Test.Tasty.HUnit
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
      ]
