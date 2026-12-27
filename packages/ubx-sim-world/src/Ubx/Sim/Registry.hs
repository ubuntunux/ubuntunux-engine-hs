{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Type-safe persistent dynamic component columns (`TypeRep` direct lookup + JSON patch/hash).
module Ubx.Sim.Registry
  ( DynamicColumn (..)
  , ComponentCodec (..)
  , mkComponentCodec
  , registerColumn
  , canonicalizeJson
  , mergeJsonPatch
  , insertTyped
  , lookupTyped
  , deleteFromColumn
  , patchColumnJson
  , columnToJson
  , columnCanonicalBytes
  )
where

import Data.Aeson (FromJSON, Result (..), ToJSON (..), Value (..), encode, fromJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (fromFloatDigits, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (TypeRep, Typeable, typeRep)
import GHC.Exts (Any)
import Unsafe.Coerce (unsafeCoerce)

data ComponentCodec = ComponentCodec
  { ccTypeRep :: !TypeRep
  , ccToJson :: Any -> Value
  , ccFromJson :: Value -> Either Text Any
  }

data DynamicColumn = DynamicColumn
  { dcCodec :: !ComponentCodec
  , dcValues :: !(IntMap Any)
  }

-- | Zero-serialization typed codec backed by runtime 'TypeRep' check on retrieval.
mkComponentCodec :: forall a. (Typeable a, ToJSON a, FromJSON a) => ComponentCodec
mkComponentCodec =
  ComponentCodec
    { ccTypeRep = typeRep (Proxy @a)
    , ccToJson = \raw -> toJSON (unsafeCoerce raw :: a)
    , ccFromJson = \v -> case fromJSON @a v of
        Success x -> Right (unsafeCoerce x)
        Error err -> Left (T.pack err)
    }

registerColumn ::
  forall a.
  (Typeable a, ToJSON a, FromJSON a) => Text -> Map Text DynamicColumn -> Map Text DynamicColumn
registerColumn name =
  Map.insertWith (\_ old -> old) name (DynamicColumn (mkComponentCodec @a) IM.empty)

-- | Normalizes `-0.0` to `+0.0` for deterministic cross-run BLAKE3 hashing.
canonicalizeJson :: Value -> Value
canonicalizeJson (Number n) =
  let d = toRealFloat n :: Double
   in if d == 0.0 then Number (fromFloatDigits (0.0 :: Double)) else Number n
canonicalizeJson (Object o) = Object (KM.map canonicalizeJson o)
canonicalizeJson (Array a) = Array (fmap canonicalizeJson a)
canonicalizeJson other = other

mergeJsonPatch :: Value -> Value -> Value
mergeJsonPatch (Object base) (Object patch) = Object (KM.unionWith mergeJsonPatch base patch)
mergeJsonPatch _ newVal = newVal

insertTyped :: forall a. Typeable a => Int -> a -> DynamicColumn -> Either Text DynamicColumn
insertTyped key val col
  | col.dcCodec.ccTypeRep /= typeRep (Proxy @a) = Left "component TypeRep mismatch on insert"
  | otherwise = Right col {dcValues = IM.insert key (unsafeCoerce val) col.dcValues}

lookupTyped :: forall a. Typeable a => Int -> DynamicColumn -> Maybe a
lookupTyped key col
  | col.dcCodec.ccTypeRep /= typeRep (Proxy @a) = Nothing
  | otherwise = fmap unsafeCoerce (IM.lookup key col.dcValues)

deleteFromColumn :: Int -> DynamicColumn -> DynamicColumn
deleteFromColumn key col = col {dcValues = IM.delete key col.dcValues}

columnToJson :: Int -> DynamicColumn -> Maybe Value
columnToJson key col = fmap (canonicalizeJson . col.dcCodec.ccToJson) (IM.lookup key col.dcValues)

patchColumnJson :: Int -> Value -> DynamicColumn -> Either Text DynamicColumn
patchColumnJson key patch col =
  let merged = case IM.lookup key col.dcValues of
        Just raw -> mergeJsonPatch (col.dcCodec.ccToJson raw) patch
        Nothing -> patch
   in do
        raw' <- col.dcCodec.ccFromJson merged
        Right col {dcValues = IM.insert key raw' col.dcValues}

columnCanonicalBytes :: Text -> DynamicColumn -> ByteString
columnCanonicalBytes name col =
  let items = [(k, canonicalizeJson (col.dcCodec.ccToJson v)) | (k, v) <- IM.toAscList col.dcValues]
   in TE.encodeUtf8 name <> ":" <> BL.toStrict (encode (toJSON items))
