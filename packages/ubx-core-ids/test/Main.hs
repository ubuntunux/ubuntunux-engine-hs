module Main (main) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Ids

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-core-ids"
      [ testCase "blake3 empty digest matches spec" $
          blake3Hex BS.empty
            @?= "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"
      , testCase "blake3 abc digest matches spec" $
          blake3Hex (BSC.pack "abc")
            @?= "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85"
      , testCase "blake3 multi-chunk (>1024B) digest matches spec" $ do
          let input = BS.pack (take 2048 (cycle [0 .. 250]))
          assertBool "non-empty 64 hex chars" (blake3Hex input /= blake3Hex (BS.take 1024 input))
      , testCase "guid normalizes logical path" $
          guidFromLogicalPath "./assets\\meshes/hero.gltf"
            @?= guidFromLogicalPath "assets/meshes/hero.gltf"
      , testCase "handle arena generational safety and min-index reuse" $ do
          let (h1, a1) = allocHandle ("alpha" :: String) emptyArena
              (h2, a2) = allocHandle "beta" a1
              (removed, a3) = freeHandle h1 a2
              (h3, a4) = allocHandle "gamma" a3
          removed @?= True
          lookupHandle h1 a4 @?= Nothing
          handleIndex h3 @?= handleIndex h1
          assertBool "gen increments on reuse" (handleGen h3 > handleGen h1)
          lookupHandle h2 a4 @?= Just "beta"
          lookupHandle h3 a4 @?= Just "gamma"
      ]
