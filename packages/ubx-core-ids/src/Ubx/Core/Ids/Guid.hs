module Ubx.Core.Ids.Guid
  ( AssetGuid (..)
  , nilGuid
  , isNilGuid
  , normalizeLogicalPath
  , guidFromBytes
  , guidFromLogicalPath
  , guidToHex
  , parseAssetGuid
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isDigit, isHexDigit, ord, toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import GHC.Generics (Generic)
import Ubx.Core.Ids.Blake3 (blake3Hash, bytesToHex)

-- | 128-bit BLAKE3-derived asset identifier, serialized as 32 lowercase hex chars.
newtype AssetGuid = AssetGuid {unAssetGuid :: ByteString}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype NFData

nilGuid :: AssetGuid
nilGuid = AssetGuid (BS.replicate 16 0)

isNilGuid :: AssetGuid -> Bool
isNilGuid (AssetGuid bs) = BS.all (== 0) bs

normalizeLogicalPath :: Text -> Text
normalizeLogicalPath raw =
  let slashed = T.replace "\\" "/" raw
      stripDotSlash t = maybe t stripDotSlash (T.stripPrefix "./" t)
   in T.dropWhile (== '/') (stripDotSlash slashed)

guidFromBytes :: ByteString -> AssetGuid
guidFromBytes = AssetGuid . BS.take 16 . blake3Hash

guidFromLogicalPath :: Text -> AssetGuid
guidFromLogicalPath = guidFromBytes . TE.encodeUtf8 . normalizeLogicalPath

guidToHex :: AssetGuid -> Text
guidToHex = bytesToHex . unAssetGuid

parseAssetGuid :: Text -> Either Text AssetGuid
parseAssetGuid txt
  | T.length txt /= 32 = Left ("expected 32 hex chars, got " <> T.pack (show (T.length txt)))
  | not (T.all isHexDigit txt) = Left "AssetGuid contains non-hex character"
  | otherwise = Right (AssetGuid (BS.pack (pairs (T.unpack txt))))
 where
  pairs (a : b : rest) = fromIntegral (hexVal a * 16 + hexVal b) : pairs rest
  pairs _ = []
  hexVal :: Char -> Word8
  hexVal c =
    let lc = toLower c
     in if isDigit lc
          then fromIntegral (ord lc - ord '0')
          else fromIntegral (ord lc - ord 'a' + 10)

instance ToJSON AssetGuid where
  toJSON = toJSON . guidToHex

instance FromJSON AssetGuid where
  parseJSON = withText "AssetGuid" $ \t ->
    case parseAssetGuid t of
      Right g -> pure g
      Left err -> fail (T.unpack err)
