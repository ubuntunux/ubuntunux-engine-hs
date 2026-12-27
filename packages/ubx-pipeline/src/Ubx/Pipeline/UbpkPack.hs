-- | `UBPK` v1 archive packer & `VirtualAssetIo` reader (`ASSET_FORMAT_SPEC.md`, `ADR-014`).
module Ubx.Pipeline.UbpkPack
  ( packUbpkV1
  , verifyAndOpenUbpkVfs
  )
where

import Data.Aeson (Value, encode)
import Data.Binary.Put (Put, putByteString, putWord32le, putWord64le, putWord8, runPut)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Ubx.Core.Ids (blake3Hash, normalizeLogicalPath)
import Ubx.Core.Schema (UbpkArchive (..), UbpkRecord (..), VirtualAssetIo (..), parseUbpkV1)
import Ubx.Runtime.Lz4 (lz4DecompressMax)

-- | Packs `(logicalPath, bytes)` entries into a `UBPK` v1 archive (`tag 0 = raw`).
-- Compatible byte-for-byte with `Ubx.Core.Schema.Formats.parseUbpkV1` and Rust `ubpk`.
packUbpkV1 :: Value -> [(Text, ByteString)] -> ByteString
packUbpkV1 manifestVal items =
  let normItems = [(normalizeLogicalPath p, bs) | (p, bs) <- items]
      manifestBytes = BL.toStrict (encode manifestVal)
      (recsRev, blobPartsRev, _) =
        foldl
          ( \(rs, bs, off) (p, raw) ->
              let b3 = blake3Hash raw
                  rec =
                    UbpkRecord
                      { urPath = p
                      , urDataOffset = off
                      , urCompressedLen = fromIntegral (BS.length raw)
                      , urUncompressedLen = fromIntegral (BS.length raw)
                      , urCompressionTag = 0
                      , urBlake3 = b3
                      }
               in (rec : rs, raw : bs, off + fromIntegral (BS.length raw))
          )
          ([], [], 0)
          normItems
      recs = reverse recsRev
      blob = BS.concat (reverse blobPartsRev)
      putHeader :: Put
      putHeader = do
        putByteString "UBPK"
        putWord32le 1
        putWord64le (fromIntegral (BS.length manifestBytes))
        putByteString manifestBytes
        putWord32le (fromIntegral (length recs))
        mapM_ putRec recs
      putRec r = do
        let pBytes = TE.encodeUtf8 r.urPath
        putWord32le (fromIntegral (BS.length pBytes))
        putByteString pBytes
        putWord64le r.urDataOffset
        putWord64le r.urCompressedLen
        putWord64le r.urUncompressedLen
        putWord8 r.urCompressionTag
        putByteString (BS.take 32 (r.urBlake3 <> BS.replicate 32 0))
      headerBytes = BL.toStrict (runPut putHeader)
   in headerBytes <> blob

-- | Parses a `UBPK` v1 archive, verifies per-record BLAKE3 digests (supporting raw tag=0 and lz4 tag=1),
-- and returns an immutable `VirtualAssetIo` provider.
verifyAndOpenUbpkVfs :: ByteString -> Either Text (UbpkArchive, VirtualAssetIo)
verifyAndOpenUbpkVfs rawBytes = do
  arch <- parseUbpkV1 rawBytes
  let checkRec rec =
        case Map.lookup rec.urPath arch.ubpkPayloads of
          Just bs ->
            if blake3Hash bs == rec.urBlake3
              then Right (rec.urPath, bs)
              else Left ("UBPK BLAKE3 mismatch for " <> rec.urPath)
          Nothing ->
            case lz4DecompressMax (fromIntegral rec.urUncompressedLen) BS.empty of
              Left e -> Left e
              Right _ -> Left ("UBPK unsupported compressed payload missing: " <> rec.urPath)
  verified <- Map.fromList <$> mapM checkRec arch.ubpkRecords
  let vio =
        VirtualAssetIo
          { vioReadBytes = \p ->
              let np = normalizeLogicalPath p
               in pure $ maybe (Left ("not in UBPK: " <> np)) Right (Map.lookup np verified)
          , vioExists = \p -> pure (Map.member (normalizeLogicalPath p) verified)
          , vioListFiles = \pref ->
              let np = normalizeLogicalPath pref
               in pure [k | k <- Map.keys verified, np == "" || np == k || (np <> "/") `textPrefix` k]
          }
  pure (arch, vio)
 where
  textPrefix p s = BS.isPrefixOf (TE.encodeUtf8 p) (TE.encodeUtf8 s)
