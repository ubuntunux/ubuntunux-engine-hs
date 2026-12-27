module Ubx.Render.MeshAssets
  ( LoadedMeshData (..)
  , proceduralUnitCube
  , loadMeshViaVfs
  )
where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word32)
import System.FilePath (takeDirectory, (</>))
import Ubx.Core.Math (Vec2 (..), Vec3 (..))
import Ubx.Core.Schema
  ( StaticMeshData (..)
  , StaticVertexData (..)
  , VirtualAssetIo (..)
  , loadGltfSeparate
  )
import Ubx.Render.Types (StaticVertex (..))

data LoadedMeshData = LoadedMeshData
  { lmdVertices :: ![StaticVertex]
  , lmdIndices :: ![Word32]
  }
  deriving stock (Eq, Show)

-- | Outward CW unit cube from y=0..1, x/z=-0.5..0.5 (fallback when glTF isn't present).
proceduralUnitCube :: LoadedMeshData
proceduralUnitCube =
  let face (p0, p1, p2, p3) n =
        (
          [ StaticVertex p0 n (Vec2 0 0)
          , StaticVertex p1 n (Vec2 1 0)
          , StaticVertex p2 n (Vec2 1 1)
          , StaticVertex p3 n (Vec2 0 1)
          ]
        , [0, 1, 2, 0, 2, 3]
        )
      quads =
        [ face
            (Vec3 (-0.5) 0 (-0.5), Vec3 (-0.5) 1 (-0.5), Vec3 0.5 1 (-0.5), Vec3 0.5 0 (-0.5))
            (Vec3 0 0 (-1))
        , face (Vec3 0.5 0 0.5, Vec3 0.5 1 0.5, Vec3 (-0.5) 1 0.5, Vec3 (-0.5) 0 0.5) (Vec3 0 0 1)
        , face
            (Vec3 (-0.5) 0 0.5, Vec3 (-0.5) 1 0.5, Vec3 (-0.5) 1 (-0.5), Vec3 (-0.5) 0 (-0.5))
            (Vec3 (-1) 0 0)
        , face (Vec3 0.5 0 (-0.5), Vec3 0.5 1 (-0.5), Vec3 0.5 1 0.5, Vec3 0.5 0 0.5) (Vec3 1 0 0)
        , face (Vec3 (-0.5) 1 (-0.5), Vec3 (-0.5) 1 0.5, Vec3 0.5 1 0.5, Vec3 0.5 1 (-0.5)) (Vec3 0 1 0)
        , face (Vec3 (-0.5) 0 0.5, Vec3 (-0.5) 0 (-0.5), Vec3 0.5 0 (-0.5), Vec3 0.5 0 0.5) (Vec3 0 (-1) 0)
        ]
      go _ [] vs is = (vs, is)
      go base ((qvs, qis) : rest) vs is =
        go (base + fromIntegral (length qvs)) rest (vs <> qvs) (is <> map (+ base) qis)
      (allV, allI) = go 0 quads [] []
   in LoadedMeshData allV allI

loadMeshViaVfs :: VirtualAssetIo -> Text -> IO LoadedMeshData
loadMeshViaVfs vfs logicalGltf = do
  eGltf <- vfs.vioReadBytes logicalGltf
  case eGltf of
    Left _ -> pure proceduralUnitCube
    Right gltfBytes -> do
      let binPath =
            T.pack
              (takeDirectory (T.unpack logicalGltf) </> T.unpack (T.replace ".gltf" ".bin" (lastSeg logicalGltf)))
      eBin <- vfs.vioReadBytes binPath
      case eBin of
        Left _ -> pure proceduralUnitCube
        Right binBytes
          | BS.null binBytes -> pure proceduralUnitCube
          | otherwise ->
              case loadGltfSeparate gltfBytes binBytes of
                Left _ -> pure proceduralUnitCube
                Right sm ->
                  pure $
                    LoadedMeshData
                      [StaticVertex v.svPosition v.svNormal v.svUv | v <- V.toList sm.smVertices]
                      (V.toList sm.smIndices)
 where
  lastSeg p = last (T.splitOn "/" p)
