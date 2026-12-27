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
      ]
