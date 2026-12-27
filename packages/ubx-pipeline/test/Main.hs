module Main (main) where

import Data.Aeson (object, (.=))
import Data.Either (isLeft, isRight)
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Schema (VirtualAssetIo (..))
import Ubx.Pipeline
import Ubx.Runtime (generateEd25519KeyPair)

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-pipeline"
      [ testCase "reverse-ref DAG propagates transitive --impact" $ do
          let eMesh = AssetDbEntry "assets/meshes/a.gltf" "g1" "mesh" 10 "h1" []
              eMat = AssetDbEntry "assets/mat/m.matinst" "g2" "material_instance" 10 "h2" ["assets/meshes/a.gltf"]
              eScene = AssetDbEntry "assets/scenes/s.scene" "g3" "scene" 10 "h3" ["assets/mat/m.matinst"]
              dag = buildReverseDag [eMesh, eMat, eScene]
              snap = AssetDbSnapshot 1 [eMesh, eMat, eScene] dag "root" Nothing Nothing
              rep = computeImpact snap "assets/meshes/a.gltf"
          rep.irDirectDependents @?= ["assets/mat/m.matinst"]
          rep.irTransitiveDependents @?= ["assets/mat/m.matinst", "assets/scenes/s.scene"]
      , testCase "Ed25519 signed AssetDb snapshot rejects tampering" $ do
          kp <- generateEd25519KeyPair
          let snap0 = AssetDbSnapshot 1 [] mempty "abc" Nothing Nothing
              signed = signAssetDbSnapshot kp snap0
          assertBool "valid signature passes" (isRight (verifyAssetDbSnapshot signed))
          let tampered = signed {adsRootBlake3 = "def"}
          assertBool "tampered snapshot rejected" (isLeft (verifyAssetDbSnapshot tampered))
      , testCase "UBPK v1 pack -> verifyAndOpenUbpkVfs roundtrip" $ do
          let items =
                [ ("assets/a.json", "{\"hello\":1}")
                , ("assets/b.bin", "BINARY_PAYLOAD_XYZ")
                ]
              pak = packUbpkV1 (object ["layer" .= ("test" :: String)]) items
          case verifyAndOpenUbpkVfs pak of
            Left err -> assertFailure (show err)
            Right (_, vio) -> do
              r1 <- vio.vioReadBytes "assets/a.json"
              r1 @?= Right "{\"hello\":1}"
              listed <- vio.vioListFiles "assets"
              listed @?= ["assets/a.json", "assets/b.bin"]
      , testCase "AssetDb atomic revision rollback restores prior snapshot" $ do
          let s1 = AssetDbSnapshot 1 [] mempty "h1" Nothing Nothing
              s2 = AssetDbSnapshot 2 [] mempty "h2" Nothing Nothing
              hist = commitRevision s2 (commitRevision s1 (AssetDbHistory []))
          case rollbackRevision 1 hist of
            Left err -> assertFailure (show err)
            Right (restored, AssetDbHistory revs) -> do
              restored.adsRootBlake3 @?= "h1"
              length revs @?= 1
      ]
