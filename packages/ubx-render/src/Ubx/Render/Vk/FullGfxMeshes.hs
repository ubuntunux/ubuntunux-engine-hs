-- | Showcase mesh loader/generator uploading all 8 `ShowcaseMeshKind`s into `GeometryArena`
-- (`32B StaticVertex` compatible, graceful procedural fallbacks when glTF files are absent).
module Ubx.Render.Vk.FullGfxMeshes
  ( uploadShowcaseMeshes
  , uploadShowcaseMeshesWithTerrain
  , buildProceduralTextures
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Vector qualified as V
import Data.Word (Word32, Word8)
import System.Directory (doesFileExist)
import System.FilePath (replaceExtension, (</>))
import Ubx.Core.Math (Vec2 (..), Vec3 (..), safeNormalize)
import Ubx.Core.Schema (StaticMeshData (..), StaticVertexData (..), loadGltfSeparate)
import Ubx.Render.MeshAssets (LoadedMeshData (..), proceduralUnitCube)
import Ubx.Render.Types (StaticVertex (..))
import Ubx.Render.UltraShowcase (ShowcaseMeshKind (..))
import Ubx.Render.Vk.Arena (GeometryArena, MeshArenaSlice, appendMeshToArena)
import Ubx.Render.Vk.Context (VkContext)

loadGltfFromRoots :: [FilePath] -> FilePath -> LoadedMeshData -> IO LoadedMeshData
loadGltfFromRoots [] _ fallback = pure fallback
loadGltfFromRoots (r : rs) rel fallback = do
  let gPath = r </> rel
      bPath = replaceExtension gPath ".bin"
  okG <- doesFileExist gPath
  okB <- doesFileExist bPath
  if okG && okB
    then do
      gb <- BS.readFile gPath
      bb <- BS.readFile bPath
      case loadGltfSeparate gb bb of
        Right sm
          | not (V.null sm.smVertices) && not (V.null sm.smIndices) ->
              pure $
                LoadedMeshData
                  [StaticVertex v.svPosition v.svNormal v.svUv | v <- V.toList sm.smVertices]
                  (V.toList sm.smIndices)
        _ -> loadGltfFromRoots rs rel fallback
    else loadGltfFromRoots rs rel fallback

gridIndices :: Int -> Int -> [Word32]
gridIndices nx nz =
  [ fromIntegral v
  | iz <- [0 .. nz - 1]
  , ix <- [0 .. nx - 1]
  , let i0 = iz * (nx + 1) + ix
        i1 = i0 + 1
        i2 = i0 + (nx + 1)
        i3 = i2 + 1
  , v <- [i0, i2, i1, i1, i2, i3]
  ]

-- | 48x48 height-varied shoreline terrain: slopes from shallow seabed (y = -2.2)
-- under the ocean basin up to gentle rolling hills (y = 0..4.5) in back/left.
proceduralTerrainGrid :: LoadedMeshData
proceduralTerrainGrid =
  let nx = 48
      nz = 48
      size = 56.0 :: Float
      heightAt x z =
        let basin = exp (-(((x - 6.0) / 14.0) ** 2 + ((z + 1.5) / 12.0) ** 2))
            hill = max 0.0 (sin (x * 0.14) * cos (z * 0.13) * 1.6 + (z - 10.0) * 0.18)
            ridge = 0.25 * sin (x * 0.42 + z * 0.35)
         in hill - basin * 2.55 + ridge * (1.0 - basin * 0.5)
      sample x z =
        let h = heightAt x z
            e = 0.35
            hx = heightAt (x + e) z - heightAt (x - e) z
            hz = heightAt x (z + e) - heightAt x (z - e)
            n = safeNormalize (Vec3 (-hx) (2.0 * e) (-hz))
            u = (x + size * 0.5) / size * 6.0
            v = (z + size * 0.5) / size * 6.0
         in StaticVertex (Vec3 x h z) n (Vec2 u v)
      verts =
        [ let x = -(size * 0.5) + size * (fromIntegral ix / fromIntegral nx)
              z = -(size * 0.5) + size * (fromIntegral iz / fromIntegral nz)
           in sample x z
        | iz <- [0 .. nz]
        , ix <- [0 .. nx]
        ]
   in LoadedMeshData verts (gridIndices nx nz)

-- | 64x64 subdivided ocean plane at y=0 spanning x,z in [-24, 24] with tiled UVs [0, 4].
proceduralOceanPlane :: LoadedMeshData
proceduralOceanPlane =
  let nx = 64
      nz = 64
      size = 48.0 :: Float
      verts =
        [ let fx = fromIntegral ix / fromIntegral nx
              fz = fromIntegral iz / fromIntegral nz
              x = -(size * 0.5) + size * fx
              z = -(size * 0.5) + size * fz
           in StaticVertex (Vec3 x 0.0 z) (Vec3 0 1 0) (Vec2 (fx * 4.0) (fz * 4.0))
        | iz <- [0 .. nz]
        , ix <- [0 .. nx]
        ]
   in LoadedMeshData verts (gridIndices nx nz)

-- | 16x32 curved vertical waterfall ribbon descending from y=5.5 into y=-0.6.
proceduralWaterfallRibbon :: LoadedMeshData
proceduralWaterfallRibbon =
  let nx = 16
      nz = 32
      w = 3.8 :: Float
      h = 6.2 :: Float
      verts =
        [ let u = fromIntegral ix / fromIntegral nx
              v = fromIntegral iz / fromIntegral nz
              x = (u - 0.5) * w
              y = (1.0 - v) * h - 0.6
              z = -((v * v) * 1.45)
              n = safeNormalize (Vec3 0.0 (v * 0.45) (-1.0))
           in StaticVertex (Vec3 x y z) n (Vec2 u v)
        | iz <- [0 .. nz]
        , ix <- [0 .. nx]
        ]
   in LoadedMeshData verts (gridIndices nx nz)

-- | 24x16 UV sphere of radius 1.0 for metallic IBL/SSR & character-face shading tests.
proceduralSphere :: LoadedMeshData
proceduralSphere =
  let segs = 24
      rings = 16
      verts =
        [ let u = fromIntegral ix / fromIntegral segs
              v = fromIntegral iy / fromIntegral rings
              phi = u * 2.0 * pi
              theta = v * pi
              nx = sin theta * cos phi
              ny = cos theta
              nz = sin theta * sin phi
           in StaticVertex (Vec3 nx ny nz) (Vec3 nx ny nz) (Vec2 u v)
        | iy <- [0 .. rings]
        , ix <- [0 .. segs]
        ]
   in LoadedMeshData verts (gridIndices segs rings)

-- | Three crossed foliage cards (0, 60, 120 deg) centered on XZ, y in [0, 2.2].
proceduralFoliageCross :: LoadedMeshData
proceduralFoliageCross =
  let mkCard ang =
        let ca = cos ang
            sa = sin ang
            hw = 0.95 :: Float
            ht = 2.2 :: Float
            n = Vec3 (-sa) 0.25 ca
            p0 = Vec3 (-(ca * hw)) 0.0 (-(sa * hw))
            p1 = Vec3 (ca * hw) 0.0 (sa * hw)
            p2 = Vec3 (ca * hw) ht (sa * hw)
            p3 = Vec3 (-(ca * hw)) ht (-(sa * hw))
         in (
              [ StaticVertex p0 (safeNormalize n) (Vec2 0 1)
              , StaticVertex p1 (safeNormalize n) (Vec2 1 1)
              , StaticVertex p2 (safeNormalize n) (Vec2 1 0)
              , StaticVertex p3 (safeNormalize n) (Vec2 0 0)
              ]
            , [0, 1, 2, 0, 2, 3]
            )
      cards = [mkCard 0.0, mkCard (pi / 3.0), mkCard (2.0 * pi / 3.0)]
      combine _ [] vs is = LoadedMeshData vs is
      combine base ((cvs, cis) : rest) vs is =
        combine (base + fromIntegral (length cvs)) rest (vs <> cvs) (is <> map (+ base) cis)
   in combine 0 cards [] []

-- | Fallback silhouette block mesh with waist/torso/shoulders when glTF is missing.
proceduralMechaFallback :: LoadedMeshData
proceduralMechaFallback =
  let scaleShift sx sy sz oy (LoadedMeshData vs is) =
        LoadedMeshData
          [ StaticVertex (Vec3 (px * sx) (py * sy + oy) (pz * sz)) n uv
          | StaticVertex (Vec3 px py pz) n uv <- vs
          ]
          is
      shiftX ox (LoadedMeshData vs is) =
        LoadedMeshData
          [StaticVertex (Vec3 (px + ox) py pz) n uv | StaticVertex (Vec3 px py pz) n uv <- vs]
          is
      parts =
        [ scaleShift 0.8 1.2 0.7 0.0 proceduralUnitCube
        , scaleShift 1.4 1.3 0.9 1.2 proceduralUnitCube
        , scaleShift 0.7 0.7 0.8 2.5 proceduralUnitCube
        , scaleShift 0.45 1.1 0.45 1.3 (shiftX (-2.1) proceduralUnitCube)
        , scaleShift 0.45 1.1 0.45 1.3 (shiftX 2.1 proceduralUnitCube)
        ]
      go _ [] vs is = LoadedMeshData vs is
      go b (m : ms) vs is =
        go (b + fromIntegral (length m.lmdVertices)) ms (vs <> m.lmdVertices) (is <> map (+ b) m.lmdIndices)
   in go 0 parts [] []

-- | Uploads all 8 showcase meshes into `GeometryArena`, optionally replacing `SmTerrainGrid`
-- with a mesh built from a real `.hfield` asset.
uploadShowcaseMeshesWithTerrain ::
  VkContext ->
  FilePath ->
  Maybe LoadedMeshData ->
  GeometryArena ->
  IO (Map ShowcaseMeshKind MeshArenaSlice)
uploadShowcaseMeshesWithTerrain ctx projectRoot mTerrain arena = do
  let roots = [projectRoot, projectRoot </> "ubuntunux-engine-hs"]
  cube <- loadGltfFromRoots roots "assets/meshes/engine/unit_cube.gltf" proceduralUnitCube
  tyr <-
    loadGltfFromRoots roots "assets/meshes/dino_lancer_v/tyranno_lancer.gltf" proceduralMechaFallback
  bar <-
    loadGltfFromRoots roots "assets/meshes/dino_lancer_v/kaiju_bargas.gltf" proceduralMechaFallback
  let terrain = fromMaybe proceduralTerrainGrid mTerrain
      pairs =
        [ (SmUnitCube, cube)
        , (SmTerrainGrid, terrain)
        , (SmOceanPlane, proceduralOceanPlane)
        , (SmWaterfallRibbon, proceduralWaterfallRibbon)
        , (SmTyranno, tyr)
        , (SmBargas, bar)
        , (SmSphere, proceduralSphere)
        , (SmFoliageQuad, proceduralFoliageCross)
        ]
  slices <- mapM (\(k, m) -> (k,) <$> appendMeshToArena ctx arena m) pairs
  pure (Map.fromList slices)

-- | Uploads all 8 showcase meshes into `GeometryArena` and returns their slice map.
uploadShowcaseMeshes ::
  VkContext -> FilePath -> GeometryArena -> IO (Map ShowcaseMeshKind MeshArenaSlice)
uploadShowcaseMeshes ctx projectRoot = uploadShowcaseMeshesWithTerrain ctx projectRoot Nothing

-- | Generates 3 crisp 64x64 procedural RGBA8 bindless textures:
-- 0: architectural stone grid, 1: brushed metallic panel, 2: stylized foliage leaf card.
buildProceduralTextures :: [(Word32, Word32, ByteString)]
buildProceduralTextures =
  let sz = 64 :: Int
      mkTex f =
        ( fromIntegral sz
        , fromIntegral sz
        , BS.pack [ch | y <- [0 .. sz - 1], x <- [0 .. sz - 1], ch <- f x y]
        )
      stonePx x y =
        let mortar = (x `mod` 16 == 0) || (y `mod` 16 == 0)
            tileAlt = even ((x `div` 16) + (y `div` 16))
            grain = ((x * 37 + y * 17) `mod` 23) - 11
            base = (if mortar then 118 else if tileAlt then 196 else 174) + grain :: Int
            c = fromIntegral (max 20 (min 245 base)) :: Word8
         in [c, c, fromIntegral (min 255 (fromIntegral c + 6 :: Int)), 255]
      metalPx x y =
        let seam = x == 0 || y == 0 || x == 32 || y == 32
            brush = ((y * 13 + x) `mod` 15) - 7
            base = (if seam then 95 else 188) + brush :: Int
            c = fromIntegral (max 30 (min 248 base)) :: Word8
         in [ c
            , fromIntegral (min 255 (fromIntegral c + 4 :: Int))
            , fromIntegral (min 255 (fromIntegral c + 12 :: Int))
            , 255
            ]
      leafPx x y =
        let fx = (fromIntegral x / 63.0 :: Float) * 2.0 - 1.0
            fy = fromIntegral y / 63.0 :: Float
            width = sin (fy * pi) * 0.88
            inside = abs fx <= width && fy > 0.04 && fy < 0.98
            vein = abs fx < 0.05 || abs (abs fx - (fy * 0.5)) < 0.04
         in if not inside
              then [0, 0, 0, 0]
              else
                if vein
                  then [96, 178, 52, 255]
                  else [68, 148 + fromIntegral (floor (fy * 48.0) :: Int), 44, 255]
   in [mkTex stonePx, mkTex metalPx, mkTex leafPx]
