-- | Pure Haskell readers for `ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md` (`ADR-014`).
module Ubx.Core.Schema.Formats
  ( ShaderReflectMember (..)
  , ShaderReflectDescriptor (..)
  , ShaderReflectData (..)
  , ShaderReflectArtifact (..)
  , validateShaderArtifact
  , DdsImage (..)
  , parseDdsDx10
  , HeightField (..)
  , sampleHeightBilinear
  , UbpkRecord (..)
  , UbpkArchive (..)
  , parseUbpkV1
  )
where

import Control.DeepSeq (NFData)
import Control.Monad (when)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value
  , eitherDecodeStrict'
  , withObject
  , (.!=)
  , (.:)
  , (.:?)
  )
import Data.Binary.Get (Get, getByteString, getWord32le, getWord64le, getWord8, runGetOrFail, skip)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word32, Word64, Word8)
import GHC.Generics (Generic)
import Ubx.Core.Ids (blake3Hex)
import Ubx.Core.Schema.JsonSchema (HasJsonSchema (..))

data ShaderReflectMember = ShaderReflectMember
  { srmName :: !Text
  , srmOffset :: !Word32
  , srmByteSize :: !Word32
  , srmTypeDesc :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance NFData ShaderReflectMember
instance HasJsonSchema ShaderReflectMember
instance ToJSON ShaderReflectMember
instance FromJSON ShaderReflectMember where
  parseJSON = withObject "ShaderReflectMember" $ \o ->
    ShaderReflectMember <$> o .: "name" <*> o .: "offset" <*> o .: "byte_size" <*> o .: "type_desc"

data ShaderReflectDescriptor = ShaderReflectDescriptor
  { srdSet :: !Word32
  , srdBinding :: !Word32
  , srdDescriptorType :: !Text
  , srdName :: !Text
  , srdCount :: !Word32
  , srdByteSize :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance NFData ShaderReflectDescriptor
instance HasJsonSchema ShaderReflectDescriptor
instance ToJSON ShaderReflectDescriptor
instance FromJSON ShaderReflectDescriptor where
  parseJSON = withObject "ShaderReflectDescriptor" $ \o ->
    ShaderReflectDescriptor
      <$> o .: "set"
      <*> o .: "binding"
      <*> o .: "descriptor_type"
      <*> o .: "name"
      <*> o .:? "count" .!= 1
      <*> o .:? "byte_size" .!= 0

data ShaderReflectData = ShaderReflectData
  { srEntryPoint :: !Text
  , srExecutionModel :: !Text
  , srPushConstantBytes :: !Word32
  , srPushConstantMembers :: ![ShaderReflectMember]
  , srDescriptors :: ![ShaderReflectDescriptor]
  , srDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance NFData ShaderReflectData
instance HasJsonSchema ShaderReflectData
instance ToJSON ShaderReflectData
instance FromJSON ShaderReflectData where
  parseJSON = withObject "ShaderReflectData" $ \o ->
    ShaderReflectData
      <$> o .: "entry_point"
      <*> o .: "execution_model"
      <*> o .: "push_constant_bytes"
      <*> o .:? "push_constant_members" .!= []
      <*> o .:? "descriptors" .!= []
      <*> o .:? "diagnostics" .!= []

data ShaderReflectArtifact = ShaderReflectArtifact
  { sraSchemaVersion :: !Int
  , sraLogicalShaderId :: !Text
  , sraFrontend :: !Text
  , sraStage :: !Text
  , sraEntryPoint :: !Text
  , sraSpvPath :: !Text
  , sraSpvBlake3 :: !Text
  , sraWordCount :: !Word32
  , sraReflection :: !ShaderReflectData
  }
  deriving stock (Eq, Show, Generic)

instance NFData ShaderReflectArtifact
instance HasJsonSchema ShaderReflectArtifact
instance ToJSON ShaderReflectArtifact
instance FromJSON ShaderReflectArtifact where
  parseJSON = withObject "ShaderReflectArtifact" $ \o ->
    ShaderReflectArtifact
      <$> o .: "schema_version"
      <*> o .: "logical_shader_id"
      <*> o .: "frontend"
      <*> o .: "stage"
      <*> o .: "entry_point"
      <*> o .: "spv_path"
      <*> o .: "spv_blake3"
      <*> o .: "word_count"
      <*> o .: "reflection"

validateShaderArtifact :: ShaderReflectArtifact -> ByteString -> Either Text ()
validateShaderArtifact art spvBytes
  | art.sraSchemaVersion /= 1 = Left "unsupported ShaderReflectArtifact schema_version"
  | BS.length spvBytes < 4 || BS.length spvBytes `mod` 4 /= 0 = Left "SPIR-V byte length invalid"
  | not (checkSpvMagic spvBytes) = Left "SPIR-V magic mismatch (expected 0x07230203)"
  | fromIntegral (BS.length spvBytes `div` 4) /= art.sraWordCount =
      Left "SPIR-V word_count mismatch"
  | blake3Hex spvBytes /= art.sraSpvBlake3 = Left "SPIR-V BLAKE3 digest mismatch"
  | art.sraReflection.srPushConstantBytes > 128 =
      Left "PushConstant exceeds 128-byte Vulkan minimum limit"
  | otherwise = mapM_ checkMat3Align art.sraReflection.srPushConstantMembers
 where
  checkSpvMagic bs =
    case runGetOrFail getWord32le (BL.fromStrict (BS.take 4 bs)) of
      Right (_, _, m) -> m == 0x07230203
      Left _ -> False
  checkMat3Align m
    | "mat3" `T.isInfixOf` T.toLower m.srmTypeDesc && m.srmOffset `mod` 16 /= 0 =
        Left ("mat3 member misaligned (not 16B): " <> m.srmName)
    | otherwise = Right ()

data DdsImage = DdsImage
  { ddsWidth :: !Word32
  , ddsHeight :: !Word32
  , ddsMipCount :: !Word32
  , ddsDxgiFormat :: !Word32
  , ddsPayload :: !ByteString
  }
  deriving stock (Eq, Show, Generic)

parseDdsDx10 :: ByteString -> Either Text DdsImage
parseDdsDx10 bs
  | BS.length bs < 148 = Left "DDS buffer shorter than 148-byte DX10 header"
  | BS.take 4 bs /= "DDS " = Left "DDS magic mismatch"
  | otherwise =
      case runGetOrFail parser (BL.fromStrict (BS.take 148 bs)) of
        Left (_, _, err) -> Left (T.pack err)
        Right (_, _, img) -> Right img {ddsPayload = BS.drop 148 bs}
 where
  parser :: Get DdsImage
  parser = do
    skip 12
    h <- getWord32le
    w <- getWord32le
    skip 8
    mips <- getWord32le
    skip (128 - 32)
    dxgi <- getWord32le
    skip 16
    pure (DdsImage w h mips dxgi (BS.drop 148 bs))

data HeightField = HeightField
  { hfWidth :: !Int
  , hfHeight :: !Int
  , hfCellSizeM :: !Float
  , hfOriginX :: !Float
  , hfOriginZ :: !Float
  , hfHeights :: !(Vector Float)
  , hfHoleMask :: !(Vector Bool)
  }
  deriving stock (Eq, Show)

instance HasJsonSchema HeightField where
  jsonSchema = jsonSchema @Value

instance ToJSON HeightField where
  toJSON hf =
    toJSON $
      Map.fromList
        [ ("width" :: Text, toJSON hf.hfWidth)
        , ("height", toJSON hf.hfHeight)
        , ("cell_size_m", toJSON hf.hfCellSizeM)
        , ("origin_xz", toJSON [hf.hfOriginX, hf.hfOriginZ])
        , ("heights", toJSON (VU.toList hf.hfHeights))
        , ("hole_mask", toJSON (VU.toList hf.hfHoleMask))
        ]

instance FromJSON HeightField where
  parseJSON = withObject "HeightField" $ \o -> do
    w <- o .: "width"
    h <- o .: "height"
    cs <- o .: "cell_size_m"
    oxz <- o .: "origin_xz"
    (ox, oz) <- case oxz of
      [a, b] -> pure (a, b)
      _ -> fail "origin_xz must have length 2"
    hs <- o .: "heights"
    hm <- o .:? "hole_mask" .!= replicate (w * h) False
    pure (HeightField w h cs ox oz (VU.fromList hs) (VU.fromList hm))

sampleHeightBilinear :: HeightField -> Float -> Float -> Maybe Float
sampleHeightBilinear hf x z =
  let w = hf.hfWidth
      h = hf.hfHeight
      fx = (x - hf.hfOriginX) / hf.hfCellSizeM
      fz = (z - hf.hfOriginZ) / hf.hfCellSizeM
   in if w < 2 || h < 2 || fx < 0 || fz < 0 || fx > fromIntegral (w - 1) || fz > fromIntegral (h - 1)
        then Nothing
        else
          let x0 = min (floor fx) (w - 2)
              z0 = min (floor fz) (h - 2)
              tx = fx - fromIntegral x0
              tz = fz - fromIntegral z0
              idx cx cz = cz * w + cx
              i00 = idx x0 z0
              i10 = idx (x0 + 1) z0
              i01 = idx x0 (z0 + 1)
              i11 = idx (x0 + 1) (z0 + 1)
              isHole i = i >= VU.length hf.hfHoleMask || hf.hfHoleMask VU.! i
           in if isHole i00 || isHole i10 || isHole i01 || isHole i11
                then Nothing
                else
                  let h00 = hf.hfHeights VU.! i00
                      h10 = hf.hfHeights VU.! i10
                      h01 = hf.hfHeights VU.! i01
                      h11 = hf.hfHeights VU.! i11
                      top = h00 + (h10 - h00) * tx
                      bot = h01 + (h11 - h01) * tx
                   in Just (top * (1.0 - tz) + bot * tz)

data UbpkRecord = UbpkRecord
  { urPath :: !Text
  , urDataOffset :: !Word64
  , urCompressedLen :: !Word64
  , urUncompressedLen :: !Word64
  , urCompressionTag :: !Word8
  , urBlake3 :: !ByteString
  }
  deriving stock (Eq, Show, Generic)

data UbpkArchive = UbpkArchive
  { ubpkVersion :: !Word32
  , ubpkManifestJson :: !Value
  , ubpkRecords :: ![UbpkRecord]
  , ubpkPayloads :: !(Map Text ByteString)
  }
  deriving stock (Eq, Show, Generic)

parseUbpkV1 :: ByteString -> Either Text UbpkArchive
parseUbpkV1 bs =
  case runGetOrFail parser (BL.fromStrict bs) of
    Left (_, _, err) -> Left (T.pack err)
    Right (_, _, (ver, manifestBytes, recs, blobStart)) -> do
      manifestVal <- either (Left . T.pack) Right (eitherDecodeStrict' manifestBytes)
      let blob = BS.drop blobStart bs
          extractPayload acc rec =
            if rec.urCompressionTag == 0
              then
                let raw = BS.take (fromIntegral rec.urCompressedLen) (BS.drop (fromIntegral rec.urDataOffset) blob)
                 in if fromIntegral (BS.length raw) /= rec.urUncompressedLen
                      then Left ("UBPK length mismatch for " <> rec.urPath)
                      else Right (Map.insert rec.urPath raw acc)
              else Right acc
      payloads <- foldl (\e r -> e >>= (`extractPayload` r)) (Right Map.empty) recs
      pure (UbpkArchive ver manifestVal recs payloads)
 where
  parser :: Get (Word32, ByteString, [UbpkRecord], Int)
  parser = do
    magic <- getByteString 4
    when (magic /= "UBPK") $ fail "bad UBPK magic"
    ver <- getWord32le
    when (ver /= 1) $ fail ("unexpected UBPK version: " <> show ver)
    mLen <- getWord64le
    mBytes <- getByteString (fromIntegral mLen)
    recCount <- getWord32le
    recs <- mapM (const readRec) [1 .. recCount]
    let headerSize =
          16
            + fromIntegral mLen
            + 4
            + sum [4 + BS.length (TE.encodeUtf8 r.urPath) + 24 + 1 + 32 | r <- recs]
    pure (ver, mBytes, recs, headerSize)
  readRec = do
    pLen <- getWord32le
    pBytes <- getByteString (fromIntegral pLen)
    dOff <- getWord64le
    cLen <- getWord64le
    uLen <- getWord64le
    tag <- getWord8
    digest <- getByteString 32
    pure (UbpkRecord (TE.decodeUtf8 pBytes) dOff cLen uLen tag digest)
