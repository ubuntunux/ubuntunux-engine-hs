-- | Layered AssetDb: BLAKE3 scanner, reverse-reference DAG (`--impact`),
-- Ed25519 manifest signing, and atomic revision rollback (`ADR-006`, `ADR-012`).
module Ubx.Pipeline.AssetDb
  ( AssetDbEntry (..)
  , AssetDbSnapshot (..)
  , AssetDbHistory (..)
  , ImpactReport (..)
  , scanProjectLayers
  , scanDirectoryBlake3
  , extractAssetReferences
  , buildReverseDag
  , computeImpact
  , signAssetDbSnapshot
  , verifyAssetDbSnapshot
  , commitRevision
  , rollbackRevision
  )
where

import Data.Aeson (FromJSON, ToJSON, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as BL
import Data.Either (rights)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Ubx.Core.Ids (blake3Hex, guidFromLogicalPath, guidToHex, normalizeLogicalPath)
import Ubx.Core.Schema (AssetLayerManifest (..), AssetMount (..), VirtualAssetIo (..))
import Ubx.Runtime
  ( Ed25519KeyPair
  , LoadedLayer (..)
  , openProjectVfs
  , publicKeyBytes
  , signPayloadEd25519
  , verifyPayloadEd25519
  )

data AssetDbEntry = AssetDbEntry
  { adeLogicalPath :: !Text
  , adeGuid :: !Text
  , adeKind :: !Text
  , adeSizeBytes :: !Int
  , adeBlake3 :: !Text
  , adeRefs :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AssetDbEntry
instance FromJSON AssetDbEntry

data AssetDbSnapshot = AssetDbSnapshot
  { adsRevision :: !Word64
  , adsEntries :: ![AssetDbEntry]
  , adsReverseDag :: !(Map Text [Text])
  , adsRootBlake3 :: !Text
  , adsSignatureB64 :: !(Maybe Text)
  , adsPublicKeyB64 :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AssetDbSnapshot
instance FromJSON AssetDbSnapshot

newtype AssetDbHistory = AssetDbHistory
  { adhRevisions :: [AssetDbSnapshot]
  }
  deriving stock (Eq, Show, Generic)

data ImpactReport = ImpactReport
  { irTarget :: !Text
  , irDirectDependents :: ![Text]
  , irTransitiveDependents :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ImpactReport
instance FromJSON ImpactReport

classifyKind :: Text -> Text
classifyKind lp =
  case takeExtension (T.unpack lp) of
    ".gltf" -> "mesh"
    ".bin" -> "mesh_bin"
    ".dds" -> "texture"
    ".png" -> "image"
    ".matinst" -> "material_instance"
    ".model" -> "model"
    ".fx" -> "effect"
    ".scene" -> "scene"
    ".scenario" -> "scenario"
    ".hfield" -> "heightfield"
    ".bank" -> "audio_bank"
    ".ogg" -> "audio_ogg"
    ".spv" -> "shader_spirv"
    ".json" -> "json"
    _ -> "blob"

isTextScanExt :: Text -> Bool
isTextScanExt lp =
  takeExtension (T.unpack lp)
    `elem` [".json", ".matinst", ".model", ".fx", ".scene", ".scenario", ".gltf", ".bank"]

-- | Extracts quoted logical asset references starting with `assets/`.
extractAssetReferences :: Text -> ByteString -> [Text]
extractAssetReferences lp raw
  | not (isTextScanExt lp) = []
  | otherwise =
      let txt = TE.decodeUtf8Lenient raw
          parts = T.splitOn "\"" txt
          refs =
            [ normalizeLogicalPath p
            | p <- parts
            , "assets/" `T.isPrefixOf` p
            , not (T.isInfixOf " " p)
            , normalizeLogicalPath p /= normalizeLogicalPath lp
            ]
       in Set.toAscList (Set.fromList refs)

buildReverseDag :: [AssetDbEntry] -> Map Text [Text]
buildReverseDag entries =
  let rawMap =
        foldl
          ( \acc e ->
              foldl
                (\m ref -> Map.insertWith (<>) ref [e.adeLogicalPath] m)
                acc
                e.adeRefs
          )
          Map.empty
          entries
   in Map.map (Set.toAscList . Set.fromList) rawMap

computeImpact :: AssetDbSnapshot -> Text -> ImpactReport
computeImpact snap rawTarget =
  let target = normalizeLogicalPath rawTarget
      direct = fromMaybe [] (Map.lookup target snap.adsReverseDag)
      bfs :: Set Text -> [Text] -> Set Text
      bfs seen [] = seen
      bfs seen (x : xs)
        | Set.member x seen = bfs seen xs
        | otherwise =
            let nexts = fromMaybe [] (Map.lookup x snap.adsReverseDag)
             in bfs (Set.insert x seen) (xs <> nexts)
      allDeps = Set.toAscList (bfs Set.empty direct)
   in ImpactReport target direct allDeps

canonicalSnapshotDigest :: [AssetDbEntry] -> Text
canonicalSnapshotDigest entries =
  let sorted = sortOn (.adeLogicalPath) entries
      linesBs = BS.intercalate "\n" [TE.encodeUtf8 (e.adeLogicalPath <> ":" <> e.adeBlake3) | e <- sorted]
   in blake3Hex linesBs

scanProjectLayers :: FilePath -> Word64 -> IO (Either Text AssetDbSnapshot)
scanProjectLayers projectRoot rev = do
  eVfs <- openProjectVfs projectRoot
  case eVfs of
    Left err -> pure (Left err)
    Right (vfs, layers) -> do
      let prefixes =
            Set.toAscList . Set.fromList $
              "assets" : concatMap (\l -> map (.amPrefix) l.llManifest.almMounts) layers
      allFiles <- fmap (Set.toAscList . Set.fromList . concat) (mapM vfs.vioListFiles prefixes)
      let realFiles = filter (not . T.isSuffixOf ".gitkeep") allFiles
      entries <- mapM (readEntry vfs) realFiles
      let validEntries = rights entries
          dag = buildReverseDag validEntries
          rootHash = canonicalSnapshotDigest validEntries
      pure (Right (AssetDbSnapshot rev validEntries dag rootHash Nothing Nothing))
 where
  readEntry vfs lp = do
    eBytes <- vfs.vioReadBytes lp
    pure $ case eBytes of
      Left err -> Left err
      Right bs ->
        Right
          AssetDbEntry
            { adeLogicalPath = lp
            , adeGuid = guidToHex (guidFromLogicalPath lp)
            , adeKind = classifyKind lp
            , adeSizeBytes = BS.length bs
            , adeBlake3 = blake3Hex bs
            , adeRefs = extractAssetReferences lp bs
            }

-- | Read-only BLAKE3 directory scanner (e.g. external reference assets like `/mnt/Workspace/StoneAge/resources`).
scanDirectoryBlake3 :: FilePath -> Int -> IO (Either Text (Int, Text))
scanDirectoryBlake3 rootDir maxFiles = do
  ok <- doesDirectoryExist rootDir
  if not ok
    then pure (Left ("directory not found: " <> T.pack rootDir))
    else do
      files <- walkFiles maxFiles rootDir
      digests <- mapM (fmap blake3Hex . BS.readFile) files
      let combined = blake3Hex (TE.encodeUtf8 (T.intercalate "\n" (sort digests)))
      pure (Right (length files, combined))
 where
  walkFiles :: Int -> FilePath -> IO [FilePath]
  walkFiles budget _ | budget <= 0 = pure []
  walkFiles budget dir = do
    names <- sort <$> listDirectory dir
    go budget names
   where
    go _ [] = pure []
    go b _ | b <= 0 = pure []
    go b (n : ns) = do
      let full = dir </> n
      isDir <- doesDirectoryExist full
      if isDir
        then do
          sub <- walkFiles b full
          rest <- go (b - length sub) ns
          pure (sub <> rest)
        else do
          rest <- go (b - 1) ns
          pure (full : rest)

signAssetDbSnapshot :: Ed25519KeyPair -> AssetDbSnapshot -> AssetDbSnapshot
signAssetDbSnapshot kp snap =
  let payload = BL.toStrict (encode (snap.adsRevision, snap.adsRootBlake3))
      sig = signPayloadEd25519 kp payload
      pub = publicKeyBytes kp
   in snap
        { adsSignatureB64 = Just (TE.decodeUtf8 (B64.encode sig))
        , adsPublicKeyB64 = Just (TE.decodeUtf8 (B64.encode pub))
        }

verifyAssetDbSnapshot :: AssetDbSnapshot -> Either Text ()
verifyAssetDbSnapshot snap =
  case (snap.adsSignatureB64, snap.adsPublicKeyB64) of
    (Just sigT, Just pubT) -> do
      sig <- either (Left . T.pack) Right (B64.decode (TE.encodeUtf8 sigT))
      pub <- either (Left . T.pack) Right (B64.decode (TE.encodeUtf8 pubT))
      let payload = BL.toStrict (encode (snap.adsRevision, snap.adsRootBlake3))
      verifyPayloadEd25519 pub sig payload
    _ -> Left "snapshot is unsigned"

commitRevision :: AssetDbSnapshot -> AssetDbHistory -> AssetDbHistory
commitRevision snap (AssetDbHistory revs) = AssetDbHistory (snap : revs)

rollbackRevision :: Word64 -> AssetDbHistory -> Either Text (AssetDbSnapshot, AssetDbHistory)
rollbackRevision targetRev (AssetDbHistory revs) =
  case break (\s -> s.adsRevision == targetRev) revs of
    (_, snap : older) -> Right (snap, AssetDbHistory (snap : older))
    _ -> Left ("revision not found: " <> T.pack (show targetRev))
