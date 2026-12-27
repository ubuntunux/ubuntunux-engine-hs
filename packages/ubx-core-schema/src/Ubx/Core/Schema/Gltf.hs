-- | GLTF_SEPARATE (.gltf + .bin) static & skinned (`JOINTS_0`/`WEIGHTS_0`) loader converting RH CCW -> LH CW.
module Ubx.Core.Schema.Gltf
  ( StaticVertexData (..)
  , StaticMeshData (..)
  , SkinnedVertexData (..)
  , SkinnedMeshData (..)
  , loadGltfSeparate
  , loadGltfSkinnedSeparate
  )
where

import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.Binary.Get (Get, getFloatle, getWord16le, getWord32le, getWord8, runGetOrFail, skip)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word32)
import Ubx.Core.Math
  ( Aabb (..)
  , Vec2 (..)
  , Vec3 (..)
  , convertGltfPosRhToLh
  , safeNormalize
  , v3Max
  , v3Min
  )

data StaticVertexData = StaticVertexData
  { svPosition :: !Vec3
  , svNormal :: !Vec3
  , svUv :: !Vec2
  }
  deriving stock (Eq, Show)

data StaticMeshData = StaticMeshData
  { smVertices :: !(Vector StaticVertexData)
  , smIndices :: !(Vector Word32)
  , smLocalAabb :: !Aabb
  , smBinUri :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data SkinnedVertexData = SkinnedVertexData
  { skPosition :: !Vec3
  , skNormal :: !Vec3
  , skUv :: !Vec2
  , skJoints :: !(Word32, Word32, Word32, Word32)
  , skWeights :: !(Float, Float, Float, Float)
  }
  deriving stock (Eq, Show)

data SkinnedMeshData = SkinnedMeshData
  { skmVertices :: !(Vector SkinnedVertexData)
  , skmIndices :: !(Vector Word32)
  , skmLocalAabb :: !Aabb
  , skmBinUri :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data GltfBufferView = GltfBufferView
  { bvByteOffset :: !Int
  , _bvByteLength :: !Int
  , bvByteStride :: !(Maybe Int)
  }

instance FromJSON GltfBufferView where
  parseJSON = withObject "BufferView" $ \o ->
    GltfBufferView <$> o .:? "byteOffset" .!= 0 <*> o .: "byteLength" <*> o .:? "byteStride"

data GltfAccessor = GltfAccessor
  { accBufferView :: !Int
  , accByteOffset :: !Int
  , accComponentType :: !Int
  , accCount :: !Int
  , _accType :: !Text
  }

instance FromJSON GltfAccessor where
  parseJSON = withObject "Accessor" $ \o ->
    GltfAccessor
      <$> o .: "bufferView"
      <*> (o .:? "byteOffset" >>= maybe (pure 0) pure)
      <*> o .: "componentType"
      <*> o .: "count"
      <*> o .: "type"

data GltfPrimitive = GltfPrimitive
  { primAttributes :: !(Map Text Int)
  , primIndices :: !(Maybe Int)
  }

instance FromJSON GltfPrimitive where
  parseJSON = withObject "Primitive" $ \o ->
    GltfPrimitive <$> o .: "attributes" <*> o .:? "indices"

newtype GltfMesh = GltfMesh [GltfPrimitive]
instance FromJSON GltfMesh where
  parseJSON = withObject "Mesh" $ \o -> GltfMesh <$> o .: "primitives"

data GltfDoc = GltfDoc
  { docBufferViews :: ![GltfBufferView]
  , docAccessors :: ![GltfAccessor]
  , docMeshes :: ![GltfMesh]
  , docBufferUris :: ![Text]
  }

newtype GltfBuffer = GltfBuffer (Maybe Text)
instance FromJSON GltfBuffer where
  parseJSON = withObject "Buffer" $ \o -> GltfBuffer <$> o .:? "uri"

instance FromJSON GltfDoc where
  parseJSON = withObject "GltfDoc" $ \o -> do
    bvs <- o .: "bufferViews"
    accs <- o .: "accessors"
    ms <- o .: "meshes"
    bufs <- o .: "buffers"
    pure (GltfDoc bvs accs ms [u | GltfBuffer (Just u) <- bufs])

loadGltfSeparate :: ByteString -> ByteString -> Either Text StaticMeshData
loadGltfSeparate gltfJson binBytes = do
  doc <- either (Left . T.pack) Right (eitherDecodeStrict' gltfJson)
  let allPrims = [p | GltfMesh ps <- doc.docMeshes, p <- ps]
  case allPrims of
    [] -> Left "glTF contains no mesh primitives"
    _ -> do
      primData <- mapM (loadPrimitive doc binBytes) allPrims
      let (allVerts, allIndices, allPositions) = mergePrimitives primData
          aabb = computeAabb allPositions
          binUri = case doc.docBufferUris of
            (u : _) -> Just u
            [] -> Nothing
      Right (StaticMeshData (V.fromList allVerts) (V.fromList allIndices) aabb binUri)
 where
  loadPrimitive doc bin prim = do
    posIdx <-
      maybe (Left "glTF primitive missing POSITION") Right (Map.lookup "POSITION" prim.primAttributes)
    positions <- map convertGltfPosRhToLh <$> readVec3Accessor doc bin posIdx
    normals <- case Map.lookup "NORMAL" prim.primAttributes of
      Just nIdx -> map (safeNormalize . convertGltfPosRhToLh) <$> readVec3Accessor doc bin nIdx
      Nothing -> pure (replicate (length positions) (Vec3 0 1 0))
    uvs <- case Map.lookup "TEXCOORD_0" prim.primAttributes of
      Just tIdx -> readVec2Accessor doc bin tIdx
      Nothing -> pure (replicate (length positions) (Vec2 0 0))
    rawIndices <- case prim.primIndices of
      Just iIdx -> readIndexAccessor doc bin iIdx
      Nothing -> pure [0 .. fromIntegral (length positions - 1)]
    let verts = zipWith3 StaticVertexData positions normals uvs
    pure (verts, flipWindingCw rawIndices, positions)

  mergePrimitives = go 0 [] [] []
   where
    go _ vs is ps [] = (vs, is, ps)
    go base vs is ps ((pvs, pis, pps) : rest) =
      let off = fromIntegral base :: Word32
          shifted = map (+ off) pis
       in go (base + length pvs) (vs <> pvs) (is <> shifted) (ps <> pps) rest

  flipWindingCw (a : b : c : rest) = a : c : b : flipWindingCw rest
  flipWindingCw xs = xs

  computeAabb [] = Aabb (Vec3 0 0 0) (Vec3 0 0 0)
  computeAabb (p : ps) = foldl (\(Aabb lo hi) v -> Aabb (v3Min lo v) (v3Max hi v)) (Aabb p p) ps

sliceAccessor ::
  GltfDoc -> ByteString -> Int -> Either Text (GltfAccessor, GltfBufferView, ByteString)
sliceAccessor doc binBytes accIdx =
  if accIdx < 0 || accIdx >= length doc.docAccessors
    then Left "glTF accessor index out of bounds"
    else
      let acc = doc.docAccessors !! accIdx
       in if acc.accBufferView < 0 || acc.accBufferView >= length doc.docBufferViews
            then Left "glTF bufferView index out of bounds"
            else
              let bv = doc.docBufferViews !! acc.accBufferView
                  start = bv.bvByteOffset + acc.accByteOffset
               in Right (acc, bv, BS.drop start binBytes)

readVec3Accessor :: GltfDoc -> ByteString -> Int -> Either Text [Vec3]
readVec3Accessor doc binBytes idx = do
  (acc, bv, slice) <- sliceAccessor doc binBytes idx
  let stride = maybe 12 (max 12) bv.bvByteStride
      parser :: Get [Vec3]
      parser =
        mapM
          (const (Vec3 <$> getFloatle <*> getFloatle <*> getFloatle <* skip (stride - 12)))
          [1 .. acc.accCount]
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict slice))

readVec2Accessor :: GltfDoc -> ByteString -> Int -> Either Text [Vec2]
readVec2Accessor doc binBytes idx = do
  (acc, bv, slice) <- sliceAccessor doc binBytes idx
  let stride = maybe 8 (max 8) bv.bvByteStride
      parser :: Get [Vec2]
      parser = mapM (const (Vec2 <$> getFloatle <*> getFloatle <* skip (stride - 8))) [1 .. acc.accCount]
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict slice))

readIndexAccessor :: GltfDoc -> ByteString -> Int -> Either Text [Word32]
readIndexAccessor doc binBytes idx = do
  (acc, _bv, slice) <- sliceAccessor doc binBytes idx
  let parser :: Get [Word32]
      parser = case acc.accComponentType of
        5123 -> mapM (const (fromIntegral <$> getWord16le)) [1 .. acc.accCount]
        5125 -> mapM (const getWord32le) [1 .. acc.accCount]
        other -> fail ("unsupported glTF index componentType: " <> show other)
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict slice))

readJointsAccessor :: GltfDoc -> ByteString -> Int -> Either Text [(Word32, Word32, Word32, Word32)]
readJointsAccessor doc binBytes idx = do
  (acc, _bv, slice) <- sliceAccessor doc binBytes idx
  let g8 = fromIntegral <$> getWord8
      g16 = fromIntegral <$> getWord16le
      parser = case acc.accComponentType of
        5121 -> mapM (const ((,,,) <$> g8 <*> g8 <*> g8 <*> g8)) [1 .. acc.accCount]
        5123 -> mapM (const ((,,,) <$> g16 <*> g16 <*> g16 <*> g16)) [1 .. acc.accCount]
        other -> fail ("unsupported JOINTS_0 componentType: " <> show other)
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict slice))

readWeightsAccessor :: GltfDoc -> ByteString -> Int -> Either Text [(Float, Float, Float, Float)]
readWeightsAccessor doc binBytes idx = do
  (acc, _bv, slice) <- sliceAccessor doc binBytes idx
  let parser =
        mapM (const ((,,,) <$> getFloatle <*> getFloatle <*> getFloatle <*> getFloatle)) [1 .. acc.accCount]
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict slice))

-- | Parses a rigged GLTF_SEPARATE mesh including `JOINTS_0` and `WEIGHTS_0` skinning attributes.
loadGltfSkinnedSeparate :: ByteString -> ByteString -> Either Text SkinnedMeshData
loadGltfSkinnedSeparate gltfJson binBytes = do
  doc <- either (Left . T.pack) Right (eitherDecodeStrict' gltfJson)
  let allPrims = [p | GltfMesh ps <- doc.docMeshes, p <- ps]
  case allPrims of
    [] -> Left "glTF contains no mesh primitives"
    (prim : _) -> do
      posIdx <- maybe (Left "glTF missing POSITION") Right (Map.lookup "POSITION" prim.primAttributes)
      positions <- map convertGltfPosRhToLh <$> readVec3Accessor doc binBytes posIdx
      normals <- case Map.lookup "NORMAL" prim.primAttributes of
        Just nIdx -> map (safeNormalize . convertGltfPosRhToLh) <$> readVec3Accessor doc binBytes nIdx
        Nothing -> pure (replicate (length positions) (Vec3 0 1 0))
      uvs <- case Map.lookup "TEXCOORD_0" prim.primAttributes of
        Just tIdx -> readVec2Accessor doc binBytes tIdx
        Nothing -> pure (replicate (length positions) (Vec2 0 0))
      joints <- case Map.lookup "JOINTS_0" prim.primAttributes of
        Just jIdx -> readJointsAccessor doc binBytes jIdx
        Nothing -> pure (replicate (length positions) (0, 0, 0, 0))
      weights <- case Map.lookup "WEIGHTS_0" prim.primAttributes of
        Just wIdx -> readWeightsAccessor doc binBytes wIdx
        Nothing -> pure (replicate (length positions) (1, 0, 0, 0))
      rawIdx <- case prim.primIndices of
        Just iIdx -> readIndexAccessor doc binBytes iIdx
        Nothing -> pure [0 .. fromIntegral (length positions - 1)]
      let verts = zipWith5 SkinnedVertexData positions normals uvs joints weights
          flipCw (a : b : c : rest) = a : c : b : flipCw rest
          flipCw xs = xs
          aabb = case positions of
            [] -> Aabb (Vec3 0 0 0) (Vec3 0 0 0)
            (p : ps) -> foldl' (\(Aabb lo hi) v -> Aabb (v3Min lo v) (v3Max hi v)) (Aabb p p) ps
          binUri = case doc.docBufferUris of
            (u : _) -> Just u
            [] -> Nothing
      Right (SkinnedMeshData (V.fromList verts) (V.fromList (flipCw rawIdx)) aabb binUri)
 where
  zipWith5 f (a : as) (b : bs) (c : cs) (d : ds) (e : es) = f a b c d e : zipWith5 f as bs cs ds es
  zipWith5 _ _ _ _ _ _ = []
