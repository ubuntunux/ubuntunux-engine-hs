-- | L3 BLAKE3/LZ4 Disk CAS, TLS 1.3-only policy, and Ed25519 signature verification (`ADR-007`, `ADR-010`).
module Ubx.Runtime.SecurityCache
  ( L3CacheEntry (..)
  , L3DiskCache (..)
  , openL3Cache
  , putL3Cache
  , getL3Cache
  , evictL3Cache
  , Tls13SecurityConfig (..)
  , defaultTls13Config
  , validateTls13Config
  , mkTls13ClientParams
  , Ed25519KeyPair (..)
  , generateEd25519KeyPair
  , publicKeyBytes
  , signPayloadEd25519
  , verifyPayloadEd25519
  , verifySignedBlob
  )
where

import Control.Monad (when)
import Crypto.Error (CryptoFailable (..))
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import Network.TLS qualified as TLS
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import Ubx.Core.Ids (blake3Hex)
import Ubx.Runtime.Lz4 (lz4Compress, lz4DecompressMax)

data L3CacheEntry = L3CacheEntry
  { lceKey :: !Text
  , lceRawSize :: !Int
  , lceStoredSize :: !Int
  , lcePinned :: !Bool
  , lceAccessSeq :: !Word64
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON L3CacheEntry
instance FromJSON L3CacheEntry

data L3DiskCache = L3DiskCache
  { l3RootDir :: !FilePath
  , l3MaxBytes :: !Int
  , l3NextSeq :: !Word64
  , l3Entries :: !(Map Text L3CacheEntry)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON L3DiskCache
instance FromJSON L3DiskCache

indexPath :: FilePath -> FilePath
indexPath dir = dir </> "l3_index.json"

entryPath :: FilePath -> Text -> FilePath
entryPath dir key = dir </> (T.unpack key <> ".lz4")

openL3Cache :: FilePath -> Int -> IO L3DiskCache
openL3Cache dir maxBytes = do
  createDirectoryIfMissing True dir
  let idx = indexPath dir
  exists <- doesFileExist idx
  if not exists
    then pure (L3DiskCache dir maxBytes 1 Map.empty)
    else do
      raw <- BS.readFile idx
      case eitherDecodeStrict' raw of
        Right c -> pure (c {l3RootDir = dir, l3MaxBytes = maxBytes})
        Left _ -> pure (L3DiskCache dir maxBytes 1 Map.empty)

saveIndex :: L3DiskCache -> IO ()
saveIndex cache = BL.writeFile (indexPath cache.l3RootDir) (encode cache)

putL3Cache :: L3DiskCache -> Bool -> ByteString -> IO (Text, L3DiskCache)
putL3Cache cache pinned payload = do
  let key = blake3Hex payload
      compressed = lz4Compress payload
      fp = entryPath cache.l3RootDir key
  createDirectoryIfMissing True cache.l3RootDir
  BS.writeFile fp compressed
  let entry = L3CacheEntry key (BS.length payload) (BS.length compressed) pinned cache.l3NextSeq
      cache1 =
        cache
          { l3NextSeq = cache.l3NextSeq + 1
          , l3Entries = Map.insert key entry cache.l3Entries
          }
  cache2 <- evictL3Cache cache1
  saveIndex cache2
  pure (key, cache2)

getL3Cache :: Int -> Text -> L3DiskCache -> IO (Either Text (ByteString, L3DiskCache))
getL3Cache maxOutBytes key cache =
  case Map.lookup key cache.l3Entries of
    Nothing -> pure (Left ("L3 cache miss: " <> key))
    Just entry -> do
      let fp = entryPath cache.l3RootDir key
      exists <- doesFileExist fp
      if not exists
        then pure (Left ("L3 cache blob missing: " <> key))
        else do
          comp <- BS.readFile fp
          case lz4DecompressMax (min maxOutBytes (max entry.lceRawSize 0)) comp of
            Left err -> pure (Left err)
            Right raw ->
              if blake3Hex raw /= key
                then pure (Left ("L3 cache BLAKE3 integrity failure: " <> key))
                else do
                  let entry' = entry {lceAccessSeq = cache.l3NextSeq}
                      cache' =
                        cache
                          { l3NextSeq = cache.l3NextSeq + 1
                          , l3Entries = Map.insert key entry' cache.l3Entries
                          }
                  saveIndex cache'
                  pure (Right (raw, cache'))

evictL3Cache :: L3DiskCache -> IO L3DiskCache
evictL3Cache cache = do
  let totalSize m = sum [e.lceStoredSize | e <- Map.elems m]
      evictable = sortOn (.lceAccessSeq) [e | e <- Map.elems cache.l3Entries, not e.lcePinned]
      go m [] = pure m
      go m (e : es)
        | totalSize m <= cache.l3MaxBytes = pure m
        | otherwise = do
            let fp = entryPath cache.l3RootDir e.lceKey
            exists <- doesFileExist fp
            when exists (removeFile fp)
            go (Map.delete e.lceKey m) es
  entries' <- go cache.l3Entries evictable
  let out = cache {l3Entries = entries'}
  saveIndex out
  pure out

data Tls13SecurityConfig = Tls13SecurityConfig
  { tscAllowedVersions :: ![TLS.Version]
  , tscRequireServerAuth :: !Bool
  , tscMaxDecompressBytes :: !Int
  }
  deriving stock (Eq, Show)

defaultTls13Config :: Tls13SecurityConfig
defaultTls13Config =
  Tls13SecurityConfig
    { tscAllowedVersions = [TLS.TLS13]
    , tscRequireServerAuth = True
    , tscMaxDecompressBytes = 64 * 1024 * 1024
    }

-- | Strictly rejects any TLS downgrade below TLS 1.3 or disabled certificate verification.
validateTls13Config :: Tls13SecurityConfig -> Either Text ()
validateTls13Config cfg
  | null cfg.tscAllowedVersions = Left "TLS config must allow TLS 1.3"
  | any (/= TLS.TLS13) cfg.tscAllowedVersions =
      Left "TLS downgrade rejected: only TLS 1.3 is permitted"
  | not cfg.tscRequireServerAuth = Left "TLS server authentication cannot be disabled"
  | cfg.tscMaxDecompressBytes <= 0 = Left "max decompression cap must be positive"
  | otherwise = Right ()

-- | Constructs a hardened `tls >= 2.0` `ClientParams` restricted strictly to `TLS13`.
mkTls13ClientParams :: String -> ByteString -> Either Text TLS.ClientParams
mkTls13ClientParams host sni = do
  validateTls13Config defaultTls13Config
  let base = TLS.defaultParamsClient host sni
      sup = base.clientSupported {TLS.supportedVersions = [TLS.TLS13]}
  pure (base {TLS.clientSupported = sup})

data Ed25519KeyPair = Ed25519KeyPair
  { ekpSecret :: !Ed.SecretKey
  , ekpPublic :: !Ed.PublicKey
  }

generateEd25519KeyPair :: IO Ed25519KeyPair
generateEd25519KeyPair = do
  sk <- Ed.generateSecretKey
  pure (Ed25519KeyPair sk (Ed.toPublic sk))

publicKeyBytes :: Ed25519KeyPair -> ByteString
publicKeyBytes kp = convert kp.ekpPublic

signPayloadEd25519 :: Ed25519KeyPair -> ByteString -> ByteString
signPayloadEd25519 kp msg = convert (Ed.sign kp.ekpSecret kp.ekpPublic msg)

verifyPayloadEd25519 :: ByteString -> ByteString -> ByteString -> Either Text ()
verifyPayloadEd25519 pubBytes sigBytes msg =
  case (Ed.publicKey pubBytes, Ed.signature sigBytes) of
    (CryptoFailed e, _) -> Left ("invalid Ed25519 public key: " <> T.pack (show e))
    (_, CryptoFailed e) -> Left ("invalid Ed25519 signature encoding: " <> T.pack (show e))
    (CryptoPassed pk, CryptoPassed sig) ->
      if Ed.verify pk msg sig
        then Right ()
        else Left "Ed25519 signature verification failed (tampered payload)"

-- | Full ADR-007 ingest check: Ed25519 signature -> BLAKE3 digest -> bounded LZ4 decompress.
verifySignedBlob ::
  Int ->
  ByteString ->
  Text ->
  ByteString ->
  ByteString ->
  Either Text ByteString
verifySignedBlob maxOut pubBytes expectedBlake3 sigBytes compressed = do
  verifyPayloadEd25519 pubBytes sigBytes compressed
  raw <- lz4DecompressMax maxOut compressed
  let actual = blake3Hex raw
  when (actual /= expectedBlake3) $
    Left ("BLAKE3 mismatch: expected " <> expectedBlake3 <> " got " <> actual)
  pure raw
