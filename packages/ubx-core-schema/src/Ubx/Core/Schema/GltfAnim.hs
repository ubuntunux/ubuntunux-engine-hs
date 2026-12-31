-- | glTF 2.0 rigged mesh, skeleton, and shared/embedded animation decoder (`Phase 8-A`).
-- Zero direct filesystem IO — consumes 'VirtualAssetIo' only and applies similarity @F * M * F@
-- RH -> LH coordinate conversion matching `assets_skinned.rs`.
module Ubx.Core.Schema.GltfAnim
  ( RiggedVertexData (..)
  , RiggedMeshData (..)
  , maxSkinBones
  , decodeGltfRiggedBytes
  , decodeGltfAnimClipsBytes
  , loadGltfRiggedViaVfs
  , loadGltfAnimClipsViaVfs
  )
where

import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.Binary.Get (Get, getFloatle, getWord16le, getWord32le, getWord8, runGetOrFail, skip)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word16, Word32)
import Ubx.Core.Math
  ( Aabb (..)
  , Mat4 (..)
  , Quat (..)
  , Vec2 (..)
  , Vec3 (..)
  , Vec4 (..)
  , convertGltfBoneMatrixRhToLh
  , convertGltfBoneTrsRhToLh
  , convertGltfPosRhToLh
  , mat4Identity
  , quatIdentity
  , quatNormalize
  , safeNormalize
  , v3Max
  , v3Min
  )
import Ubx.Core.Schema.AnimDocs
  ( AnimChannelDto (..)
  , AnimClipData (..)
  , AnimSidecarDto (..)
  , BoneDefDto (..)
  , BoneLocalTrs (..)
  , SkeletonData (..)
  , parseAnimSidecarDto
  )
import Ubx.Core.Schema.AssetLayer (VirtualAssetIo (..))

maxSkinBones :: Int
maxSkinBones = 65

data RiggedVertexData = RiggedVertexData
  { rvPosition :: !Vec3
  , rvNormal :: !Vec3
  , rvUv :: !Vec2
  , rvTangent :: !Vec4
  , rvJoints :: !(Word16, Word16, Word16, Word16)
  , rvWeights :: !(Float, Float, Float, Float)
  }
  deriving stock (Eq, Show)

data RiggedMeshData = RiggedMeshData
  { rmdVertices :: !(Vector RiggedVertexData)
  , rmdIndices :: !(Vector Word32)
  , rmdLocalAabb :: !Aabb
  , rmdHasTangents :: !Bool
  , rmdSkeleton :: !SkeletonData
  , rmdEmbeddedClips :: ![AnimClipData]
  }
  deriving stock (Eq, Show)

data GltfBv = GltfBv
  { gbvOffset :: !Int
  , gbvStride :: !(Maybe Int)
  }

instance FromJSON GltfBv where
  parseJSON = withObject "BufferView" $ \o ->
    GltfBv <$> o .:? "byteOffset" .!= 0 <*> o .:? "byteStride"

data GltfAcc = GltfAcc
  { gaBufferView :: !(Maybe Int)
  , gaOffset :: !Int
  , gaCompType :: !Int
  , gaCount :: !Int
  }

instance FromJSON GltfAcc where
  parseJSON = withObject "Accessor" $ \o ->
    GltfAcc
      <$> o .:? "bufferView"
      <*> o .:? "byteOffset" .!= 0
      <*> o .: "componentType"
      <*> o .: "count"

data GltfPrim = GltfPrim
  { gpAttrs :: !(Map Text Int)
  , gpIndices :: !(Maybe Int)
  }

instance FromJSON GltfPrim where
  parseJSON = withObject "Primitive" $ \o -> GltfPrim <$> o .: "attributes" <*> o .:? "indices"

newtype GltfMesh = GltfMesh [GltfPrim]
instance FromJSON GltfMesh where
  parseJSON = withObject "Mesh" $ \o -> GltfMesh <$> o .: "primitives"

newtype GltfBuf = GltfBuf (Maybe Text)
instance FromJSON GltfBuf where
  parseJSON = withObject "Buffer" $ \o -> GltfBuf <$> o .:? "uri"

data GltfNode = GltfNode
  { gnName :: !(Maybe Text)
  , gnChildren :: ![Int]
  , gnTranslation :: !(Maybe [Float])
  , gnRotation :: !(Maybe [Float])
  , gnScale :: !(Maybe [Float])
  }

instance FromJSON GltfNode where
  parseJSON = withObject "Node" $ \o ->
    GltfNode
      <$> o .:? "name"
      <*> o .:? "children" .!= []
      <*> o .:? "translation"
      <*> o .:? "rotation"
      <*> o .:? "scale"

data GltfSkin = GltfSkin
  { gsName :: !(Maybe Text)
  , gsJoints :: ![Int]
  , gsInverseBindMatrices :: !(Maybe Int)
  }

instance FromJSON GltfSkin where
  parseJSON = withObject "Skin" $ \o ->
    GltfSkin <$> o .:? "name" <*> o .: "joints" <*> o .:? "inverseBindMatrices"

data GltfAnimSampler = GltfAnimSampler
  { gasInput :: !Int
  , gasInterpolation :: !Text
  , gasOutput :: !Int
  }

instance FromJSON GltfAnimSampler where
  parseJSON = withObject "AnimSampler" $ \o ->
    GltfAnimSampler <$> o .: "input" <*> o .:? "interpolation" .!= "LINEAR" <*> o .: "output"

data GltfAnimTarget = GltfAnimTarget
  { gatNode :: !(Maybe Int)
  , gatPath :: !Text
  }

instance FromJSON GltfAnimTarget where
  parseJSON = withObject "AnimTarget" $ \o -> GltfAnimTarget <$> o .:? "node" <*> o .: "path"

data GltfAnimChannel = GltfAnimChannel
  { gacSampler :: !Int
  , gacTarget :: !GltfAnimTarget
  }

instance FromJSON GltfAnimChannel where
  parseJSON = withObject "AnimChannel" $ \o -> GltfAnimChannel <$> o .: "sampler" <*> o .: "target"

data GltfAnim = GltfAnim
  { gaName :: !(Maybe Text)
  , gaSamplers :: ![GltfAnimSampler]
  , gaChannels :: ![GltfAnimChannel]
  }

instance FromJSON GltfAnim where
  parseJSON = withObject "Animation" $ \o ->
    GltfAnim <$> o .:? "name" <*> o .:? "samplers" .!= [] <*> o .:? "channels" .!= []

data GltfSceneDoc = GltfSceneDoc
  { gsdBvs :: ![GltfBv]
  , gsdAccs :: ![GltfAcc]
  , gsdMeshes :: ![GltfMesh]
  , gsdBuffers :: ![GltfBuf]
  , gsdNodes :: ![GltfNode]
  , gsdSkins :: ![GltfSkin]
  , gsdAnims :: ![GltfAnim]
  }

instance FromJSON GltfSceneDoc where
  parseJSON = withObject "GltfSceneDoc" $ \o ->
    GltfSceneDoc
      <$> o .:? "bufferViews" .!= []
      <*> o .:? "accessors" .!= []
      <*> o .:? "meshes" .!= []
      <*> o .:? "buffers" .!= []
      <*> o .:? "nodes" .!= []
      <*> o .:? "skins" .!= []
      <*> o .:? "animations" .!= []

safeAt :: [a] -> Int -> Maybe a
safeAt xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (y : _) -> Just y
      [] -> Nothing

sliceAcc :: GltfSceneDoc -> ByteString -> Int -> Either Text (GltfAcc, GltfBv, ByteString)
sliceAcc doc binBytes idx = do
  acc <- maybe (Left ("accessor out of bounds: " <> T.pack (show idx))) Right (safeAt doc.gsdAccs idx)
  bvIdx <- maybe (Left "sparse/empty accessor bufferView unsupported") Right acc.gaBufferView
  bv <-
    maybe (Left ("bufferView out of bounds: " <> T.pack (show bvIdx))) Right (safeAt doc.gsdBvs bvIdx)
  pure (acc, bv, BS.drop (bv.gbvOffset + acc.gaOffset) binBytes)

runGetE :: Get a -> ByteString -> Either Text a
runGetE parser bs =
  either
    (\(_, _, e) -> Left (T.pack e))
    (\(_, _, v) -> Right v)
    (runGetOrFail parser (BL.fromStrict bs))

readFloats :: GltfSceneDoc -> ByteString -> Int -> Int -> Either Text [[Float]]
readFloats doc binBytes idx comps = do
  (acc, bv, slice) <- sliceAcc doc binBytes idx
  let elemBytes = comps * 4
      stride = maybe elemBytes (max elemBytes) bv.gbvStride
      one = mapM (const getFloatle) [1 .. comps] <* skip (stride - elemBytes)
  runGetE (mapM (const one) [1 .. acc.gaCount]) slice

readVec3s :: GltfSceneDoc -> ByteString -> Int -> Either Text [Vec3]
readVec3s doc binBytes idx = map toV3 <$> readFloats doc binBytes idx 3
 where
  toV3 [x, y, z] = Vec3 x y z
  toV3 _ = Vec3 0 0 0

readVec2s :: GltfSceneDoc -> ByteString -> Int -> Either Text [Vec2]
readVec2s doc binBytes idx = map toV2 <$> readFloats doc binBytes idx 2
 where
  toV2 [x, y] = Vec2 x y
  toV2 _ = Vec2 0 0

readVec4s :: GltfSceneDoc -> ByteString -> Int -> Either Text [Vec4]
readVec4s doc binBytes idx = map toV4 <$> readFloats doc binBytes idx 4
 where
  toV4 [x, y, z, w] = Vec4 x y z w
  toV4 _ = Vec4 0 0 0 1

readMat4s :: GltfSceneDoc -> ByteString -> Int -> Either Text [Mat4]
readMat4s doc binBytes idx = map toM <$> readFloats doc binBytes idx 16
 where
  toM [a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15] =
    Mat4 (Vec4 a0 a1 a2 a3) (Vec4 a4 a5 a6 a7) (Vec4 a8 a9 a10 a11) (Vec4 a12 a13 a14 a15)
  toM _ = mat4Identity

readScalars :: GltfSceneDoc -> ByteString -> Int -> Either Text [Float]
readScalars doc binBytes idx = concat <$> readFloats doc binBytes idx 1

readIndices :: GltfSceneDoc -> ByteString -> Int -> Either Text [Word32]
readIndices doc binBytes idx = do
  (acc, _bv, slice) <- sliceAcc doc binBytes idx
  let parser = case acc.gaCompType of
        5121 -> mapM (const (fromIntegral <$> getWord8)) [1 .. acc.gaCount]
        5123 -> mapM (const (fromIntegral <$> getWord16le)) [1 .. acc.gaCount]
        5125 -> mapM (const getWord32le) [1 .. acc.gaCount]
        other -> fail ("unsupported index componentType: " <> show other)
  runGetE parser slice

readJoints4 :: GltfSceneDoc -> ByteString -> Int -> Either Text [(Word16, Word16, Word16, Word16)]
readJoints4 doc binBytes idx = do
  (acc, bv, slice) <- sliceAcc doc binBytes idx
  let parser = case acc.gaCompType of
        5121 ->
          let s = maybe 4 (max 4) bv.gbvStride
              g = fromIntegral <$> getWord8
           in mapM (const ((,,,) <$> g <*> g <*> g <*> g <* skip (s - 4))) [1 .. acc.gaCount]
        5123 ->
          let s = maybe 8 (max 8) bv.gbvStride
              g = getWord16le
           in mapM (const ((,,,) <$> g <*> g <*> g <*> g <* skip (s - 8))) [1 .. acc.gaCount]
        other -> fail ("unsupported JOINTS_0 componentType: " <> show other)
  runGetE parser slice

normalizeWeights4 :: Float -> Float -> Float -> Float -> (Float, Float, Float, Float)
normalizeWeights4 a b c d =
  let s = a + b + c + d
   in if s > 1e-6 then (a / s, b / s, c / s, d / s) else (1.0, 0.0, 0.0, 0.0)

readWeights4 :: GltfSceneDoc -> ByteString -> Int -> Either Text [(Float, Float, Float, Float)]
readWeights4 doc binBytes idx = do
  (acc, bv, slice) <- sliceAcc doc binBytes idx
  let parser = case acc.gaCompType of
        5126 ->
          let s = maybe 16 (max 16) bv.gbvStride
           in mapM
                ( const
                    ( normalizeWeights4
                        <$> getFloatle
                        <*> getFloatle
                        <*> getFloatle
                        <*> getFloatle
                        <* skip (s - 16)
                    )
                )
                [1 .. acc.gaCount]
        5121 ->
          let s = maybe 4 (max 4) bv.gbvStride
              g = (\w -> fromIntegral w / 255.0) <$> getWord8
           in mapM (const (normalizeWeights4 <$> g <*> g <*> g <*> g <* skip (s - 4))) [1 .. acc.gaCount]
        5123 ->
          let s = maybe 8 (max 8) bv.gbvStride
              g = (\w -> fromIntegral w / 65535.0) <$> getWord16le
           in mapM (const (normalizeWeights4 <$> g <*> g <*> g <*> g <* skip (s - 8))) [1 .. acc.gaCount]
        other -> fail ("unsupported WEIGHTS_0 componentType: " <> show other)
  runGetE parser slice

isUpperBodyBone :: Text -> Bool
isUpperBodyBone name =
  let low = T.toLower name
   in any (`T.isInfixOf` low) ["spine", "chest", "neck", "head", "shoulder", "arm", "hand"]

nodeLocalTrsLh :: GltfNode -> BoneLocalTrs
nodeLocalTrsLh n =
  let tRh = case n.gnTranslation of
        Just [x, y, z] -> Vec3 x y z
        _ -> Vec3 0 0 0
      qRh = case n.gnRotation of
        Just [x, y, z, w] -> Quat w x y z
        _ -> quatIdentity
      sRh = case n.gnScale of
        Just [x, y, z] -> Vec3 x y z
        _ -> Vec3 1 1 1
      (lt, lq, ls) = convertGltfBoneTrsRhToLh (tRh, qRh, sRh)
   in BoneLocalTrs lt (quatNormalize lq) ls

decodeSkeleton :: Text -> GltfSceneDoc -> ByteString -> Either Text SkeletonData
decodeSkeleton logicalPath doc binBytes =
  case doc.gsdSkins of
    [] -> Left ("glTF contains no skin: " <> logicalPath)
    (skin : _) -> do
      let jointIds = take maxSkinBones skin.gsJoints
          nodeToBone :: IntMap Int
          nodeToBone = IM.fromList (zip jointIds [0 ..])
          parentByNode :: IntMap Int
          parentByNode =
            IM.fromList
              [ (ch, pi')
              | (pi', node) <- zip [0 ..] doc.gsdNodes
              , ch <- node.gnChildren
              ]
      ibmsRh <- case skin.gsInverseBindMatrices of
        Just accIdx -> readMat4s doc binBytes accIdx
        Nothing -> Right (replicate (length jointIds) mat4Identity)
      let mkBone bi nodeId =
            let mNode = safeAt doc.gsdNodes nodeId
                bName = fromMaybe ("bone_" <> T.pack (show bi)) (mNode >>= (.gnName))
                parentIdx = IM.lookup nodeId parentByNode >>= (`IM.lookup` nodeToBone)
                restLocal = maybe (BoneLocalTrs (Vec3 0 0 0) quatIdentity (Vec3 1 1 1)) nodeLocalTrsLh mNode
                ibmLh = convertGltfBoneMatrixRhToLh (fromMaybe mat4Identity (safeAt ibmsRh bi))
             in BoneDefDto bName parentIdx restLocal ibmLh (isUpperBodyBone bName)
      Right $
        SkeletonData
          { skdSchemaVersion = 2
          , skdName = fromMaybe logicalPath skin.gsName
          , skdBones = zipWith mkBone [0 ..] jointIds
          }

pickCubicMiddle :: Int -> [a] -> [a]
pickCubicMiddle _ [] = []
pickCubicMiddle 3 xs = go xs
 where
  go (_inT : val : _outT : rest) = val : go rest
  go _ = []
pickCubicMiddle _ xs = xs

decodeAnimations :: GltfSceneDoc -> ByteString -> Either Text [AnimClipData]
decodeAnimations doc binBytes =
  mapM decodeOne (zip [0 ..] doc.gsdAnims)
 where
  decodeOne (animIdx, anim) = do
    (byBone, maxTime) <- foldMChannel (Map.empty, 0.0) anim.gaSamplers anim.gaChannels
    let cid = fromMaybe ("clip_" <> T.pack (show (animIdx :: Int))) anim.gaName
    Right $
      AnimClipData
        { acdSchemaVersion = 2
        , acdClipId = cid
        , acdDurationSec = maxTime
        , acdFps = 60.0
        , acdLooping = True
        , acdRootBone = Just "root"
        , acdChannels = Map.elems byBone
        , acdMarkers = []
        }

  foldMChannel acc _ [] = Right acc
  foldMChannel (byBone, maxT) samplers (ch : rest) =
    case (ch.gacTarget.gatNode, safeAt samplers ch.gacSampler) of
      (Just nodeIdx, Just sampler) -> do
        let mNode = safeAt doc.gsdNodes nodeIdx
            bName = fromMaybe ("node_" <> T.pack (show nodeIdx)) (mNode >>= (.gnName))
            isCubic = sampler.gasInterpolation == "CUBICSPLINE"
            stride = if isCubic then 3 else 1
        times <- readScalars doc binBytes sampler.gasInput
        let maxT' = foldl' max maxT times
            emptyCh = AnimChannelDto bName [] [] [] []
            cur0 = Map.findWithDefault emptyCh bName byBone
            cur = if length cur0.acTimesSec < length times then cur0 {acTimesSec = times} else cur0
        cur' <- case ch.gacTarget.gatPath of
          "translation" -> do
            vals <-
              map convertGltfPosRhToLh . pickCubicMiddle stride <$> readVec3s doc binBytes sampler.gasOutput
            Right cur {acTranslations = cur.acTranslations <> vals}
          "rotation" -> do
            rawQ <- pickCubicMiddle stride <$> readVec4s doc binBytes sampler.gasOutput
            let conv (Vec4 x y z w) =
                  let (_, lq, _) = convertGltfBoneTrsRhToLh (Vec3 0 0 0, Quat w x y z, Vec3 1 1 1)
                      q = quatNormalize lq
                   in Vec4 q.qx q.qy q.qz q.qw
            Right cur {acRotationsXyzw = cur.acRotationsXyzw <> map conv rawQ}
          "scale" -> do
            vals <- pickCubicMiddle stride <$> readVec3s doc binBytes sampler.gasOutput
            Right cur {acScales = cur.acScales <> vals}
          _ -> Right cur
        foldMChannel (Map.insert bName cur' byBone, maxT') samplers rest
      _ -> foldMChannel (byBone, maxT) samplers rest

decodeGltfAnimClipsBytes :: ByteString -> ByteString -> Either Text [AnimClipData]
decodeGltfAnimClipsBytes gltfJson binBytes = do
  doc <- either (Left . T.pack) Right (eitherDecodeStrict' gltfJson)
  decodeAnimations doc binBytes

decodeGltfRiggedBytes :: Text -> ByteString -> ByteString -> Either Text RiggedMeshData
decodeGltfRiggedBytes logicalPath gltfJson binBytes = do
  doc <- either (Left . T.pack) Right (eitherDecodeStrict' gltfJson)
  skeleton <- decodeSkeleton logicalPath doc binBytes
  clips <- decodeAnimations doc binBytes
  let prims = [p | GltfMesh ps <- doc.gsdMeshes, p <- ps]
  case prims of
    [] -> Left ("glTF contains no mesh primitives: " <> logicalPath)
    _ -> do
      decoded <- mapM (decodePrim doc binBytes) prims
      let (verts, indices, positions, anyTan) = merge decoded
          aabb = case positions of
            [] -> Aabb (Vec3 0 0 0) (Vec3 0 0 0)
            (p : ps) -> foldl' (\(Aabb lo hi) v -> Aabb (v3Min lo v) (v3Max hi v)) (Aabb p p) ps
      Right $
        RiggedMeshData
          { rmdVertices = V.fromList verts
          , rmdIndices = V.fromList indices
          , rmdLocalAabb = aabb
          , rmdHasTangents = anyTan
          , rmdSkeleton = skeleton
          , rmdEmbeddedClips = clips
          }
 where
  decodePrim doc bin prim = do
    posIdx <-
      maybe (Left "skinned primitive missing POSITION") Right (Map.lookup "POSITION" prim.gpAttrs)
    positions <- map convertGltfPosRhToLh <$> readVec3s doc bin posIdx
    let vc = length positions
    normals <- case Map.lookup "NORMAL" prim.gpAttrs of
      Just i -> map (safeNormalize . convertGltfPosRhToLh) <$> readVec3s doc bin i
      Nothing -> Right (replicate vc (Vec3 0 1 0))
    uvs <- case Map.lookup "TEXCOORD_0" prim.gpAttrs of
      Just i -> readVec2s doc bin i
      Nothing -> Right (replicate vc (Vec2 0 0))
    (tangents, hasTan) <- case Map.lookup "TANGENT" prim.gpAttrs of
      Just i -> do
        ts <- readVec4s doc bin i
        let conv (Vec4 x y z w) =
              let Vec3 tx ty tz = safeNormalize (convertGltfPosRhToLh (Vec3 x y z))
               in Vec4 tx ty tz w
        Right (map conv ts, True)
      Nothing -> Right (replicate vc (Vec4 1 0 0 1), False)
    jointsIdx <-
      maybe (Left "skinned primitive missing JOINTS_0") Right (Map.lookup "JOINTS_0" prim.gpAttrs)
    weightsIdx <-
      maybe (Left "skinned primitive missing WEIGHTS_0") Right (Map.lookup "WEIGHTS_0" prim.gpAttrs)
    joints <- readJoints4 doc bin jointsIdx
    weights <- readWeights4 doc bin weightsIdx
    rawIdx <- case prim.gpIndices of
      Just i -> readIndices doc bin i
      Nothing -> Right [0 .. fromIntegral (vc - 1)]
    let verts = zipWith6 RiggedVertexData positions normals uvs tangents joints weights
    Right (verts, flipCw rawIdx, positions, hasTan)

  zipWith6 f (a : as) (b : bs) (c : cs) (d : ds) (e : es) (g : gs) =
    f a b c d e g : zipWith6 f as bs cs ds es gs
  zipWith6 _ _ _ _ _ _ _ = []

  flipCw (a : b : c : rest) = a : c : b : flipCw rest
  flipCw xs = xs

  merge = go 0 [] [] [] False
   where
    go _ vs is ps tanFlag [] = (vs, is, ps, tanFlag)
    go base vs is ps tanFlag ((pvs, pis, pps, pTan) : rest) =
      let off = fromIntegral base :: Word32
       in go (base + length pvs) (vs <> pvs) (is <> map (+ off) pis) (ps <> pps) (tanFlag || pTan) rest

parentLogicalDir :: Text -> Text
parentLogicalDir p =
  let norm = T.replace "\\" "/" p
      (dir, _) = T.breakOnEnd "/" norm
   in dir

siblingBinFallback :: Text -> Text
siblingBinFallback p =
  case T.stripSuffix ".gltf" p of
    Just stem -> stem <> ".bin"
    Nothing -> p <> ".bin"

resolveBufferViaVfs :: VirtualAssetIo -> Text -> GltfSceneDoc -> IO (Either Text ByteString)
resolveBufferViaVfs vfs logicalPath doc =
  case doc.gsdBuffers of
    (GltfBuf (Just uri) : _)
      | "data:" `T.isPrefixOf` uri ->
          case BC.breakSubstring "base64," (TE.encodeUtf8 uri) of
            (_, rest)
              | not (BS.null rest) ->
                  pure (either (Left . T.pack) Right (B64.decode (BS.drop 7 rest)))
            _ -> pure (Left ("unsupported data URI in glTF: " <> logicalPath))
      | otherwise -> vfs.vioReadBytes (parentLogicalDir logicalPath <> uri)
    _ -> vfs.vioReadBytes (siblingBinFallback logicalPath)

loadGltfRiggedViaVfs :: VirtualAssetIo -> Text -> IO (Either Text RiggedMeshData)
loadGltfRiggedViaVfs vfs logicalPath = do
  eJson <- vfs.vioReadBytes logicalPath
  case eJson of
    Left err -> pure (Left err)
    Right jsonBytes ->
      case eitherDecodeStrict' jsonBytes of
        Left err -> pure (Left (T.pack err))
        Right doc -> do
          eBin <- resolveBufferViaVfs vfs logicalPath doc
          pure $ case eBin of
            Left err -> Left err
            Right binBytes -> decodeGltfRiggedBytes logicalPath jsonBytes binBytes

applySidecar :: AnimSidecarDto -> AnimClipData -> AnimClipData
applySidecar sc clip =
  clip
    { acdClipId = fromMaybe clip.acdClipId sc.asdClipId
    , acdFps = fromMaybe clip.acdFps sc.asdFps
    , acdLooping = fromMaybe clip.acdLooping sc.asdLooping
    , acdRootBone = case sc.asdRootBone of
        Just rb -> Just rb
        Nothing -> clip.acdRootBone
    , acdMarkers = sc.asdMarkers
    }

loadGltfAnimClipsViaVfs ::
  VirtualAssetIo ->
  Text ->
  Maybe Text ->
  IO (Either Text [AnimClipData])
loadGltfAnimClipsViaVfs vfs logicalPath mSidecarPath = do
  eJson <- vfs.vioReadBytes logicalPath
  case eJson of
    Left err -> pure (Left err)
    Right jsonBytes ->
      case eitherDecodeStrict' jsonBytes of
        Left err -> pure (Left (T.pack err))
        Right doc -> do
          eBin <- resolveBufferViaVfs vfs logicalPath doc
          case eBin of
            Left err -> pure (Left err)
            Right binBytes ->
              case decodeAnimations doc binBytes of
                Left err -> pure (Left err)
                Right clips ->
                  case mSidecarPath of
                    Nothing -> pure (Right clips)
                    Just sp -> do
                      hasSc <- vfs.vioExists sp
                      if not hasSc
                        then pure (Right clips)
                        else do
                          eSc <- vfs.vioReadBytes sp
                          pure $ case eSc of
                            Left err -> Left err
                            Right scBytes ->
                              case parseAnimSidecarDto scBytes of
                                Left err -> Left err
                                Right sc -> Right (map (applySidecar sc) clips)
