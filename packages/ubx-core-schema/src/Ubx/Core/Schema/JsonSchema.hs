{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Zero-TemplateHaskell Draft 2020-12 JSON Schema generator powered purely by `GHC.Generics`.
module Ubx.Core.Schema.JsonSchema
  ( HasJsonSchema (..)
  , genericJsonSchema
  , schemaDocument
  , GSchema (..)
  )
where

import Data.Aeson (Key, Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int32, Int64)
import Data.IntMap.Strict (IntMap)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Word (Word32, Word64, Word8)
import GHC.Generics
import Ubx.Core.Ids (AssetGuid, Handle)
import Ubx.Core.Math (Aabb, Mat4, Transform, Vec2, Vec3, Vec4)

class HasJsonSchema a where
  jsonSchema :: Value
  default jsonSchema :: GSchema (Rep a) => Value
  jsonSchema = gSchema (Proxy @(Rep a))

genericJsonSchema :: forall a. GSchema (Rep a) => Value
genericJsonSchema = gSchema (Proxy @(Rep a))

schemaDocument :: forall a. HasJsonSchema a => Text -> Value
schemaDocument title =
  case jsonSchema @a of
    Object obj ->
      Object
        $ KM.insert "$schema" (String "https://json-schema.org/draft/2020-12/schema")
        $ KM.insert "title" (String title) obj
    other ->
      object
        [ "$schema" .= ("https://json-schema.org/draft/2020-12/schema" :: Text)
        , "title" .= title
        , "type" .= other
        ]

instance HasJsonSchema Value where
  jsonSchema = object []

instance HasJsonSchema Bool where
  jsonSchema = object ["type" .= ("boolean" :: Text)]

instance HasJsonSchema Int where
  jsonSchema = object ["type" .= ("integer" :: Text)]

instance HasJsonSchema Int32 where
  jsonSchema = object ["type" .= ("integer" :: Text)]

instance HasJsonSchema Int64 where
  jsonSchema = object ["type" .= ("integer" :: Text)]

instance HasJsonSchema Word8 where
  jsonSchema = object ["type" .= ("integer" :: Text), "minimum" .= (0 :: Int), "maximum" .= (255 :: Int)]

instance HasJsonSchema Word32 where
  jsonSchema = object ["type" .= ("integer" :: Text), "minimum" .= (0 :: Int)]

instance HasJsonSchema Word64 where
  jsonSchema = object ["type" .= ("integer" :: Text), "minimum" .= (0 :: Int)]

instance HasJsonSchema Float where
  jsonSchema = object ["type" .= ("number" :: Text)]

instance HasJsonSchema Double where
  jsonSchema = object ["type" .= ("number" :: Text)]

instance HasJsonSchema Text where
  jsonSchema = object ["type" .= ("string" :: Text)]

instance HasJsonSchema AssetGuid where
  jsonSchema = object ["type" .= ("string" :: Text), "minLength" .= (32 :: Int), "maxLength" .= (32 :: Int)]

instance HasJsonSchema (Handle a) where
  jsonSchema = object ["type" .= ("integer" :: Text), "minimum" .= (0 :: Int)]

instance HasJsonSchema Vec2 where
  jsonSchema =
    object
      [ "type" .= ("array" :: Text)
      , "items" .= jsonSchema @Float
      , "minItems" .= (2 :: Int)
      , "maxItems" .= (2 :: Int)
      ]

instance HasJsonSchema Vec3 where
  jsonSchema =
    object
      [ "type" .= ("array" :: Text)
      , "items" .= jsonSchema @Float
      , "minItems" .= (3 :: Int)
      , "maxItems" .= (3 :: Int)
      ]

instance HasJsonSchema Vec4 where
  jsonSchema =
    object
      [ "type" .= ("array" :: Text)
      , "items" .= jsonSchema @Float
      , "minItems" .= (4 :: Int)
      , "maxItems" .= (4 :: Int)
      ]

instance HasJsonSchema Mat4 where
  jsonSchema =
    object
      [ "type" .= ("array" :: Text)
      , "items" .= jsonSchema @Vec4
      , "minItems" .= (4 :: Int)
      , "maxItems" .= (4 :: Int)
      ]

instance HasJsonSchema Transform
instance HasJsonSchema Aabb

instance HasJsonSchema a => HasJsonSchema (Maybe a) where
  jsonSchema = object ["oneOf" .= [jsonSchema @a, object ["type" .= ("null" :: Text)]]]

instance HasJsonSchema a => HasJsonSchema [a] where
  jsonSchema = object ["type" .= ("array" :: Text), "items" .= jsonSchema @a]

instance HasJsonSchema a => HasJsonSchema (Vector a) where
  jsonSchema = object ["type" .= ("array" :: Text), "items" .= jsonSchema @a]

instance HasJsonSchema a => HasJsonSchema (Map Text a) where
  jsonSchema = object ["type" .= ("object" :: Text), "additionalProperties" .= jsonSchema @a]

instance HasJsonSchema a => HasJsonSchema (IntMap a) where
  jsonSchema = object ["type" .= ("object" :: Text), "additionalProperties" .= jsonSchema @a]

class GSchema (f :: Type -> Type) where
  gSchema :: Proxy f -> Value

class GFields (f :: Type -> Type) where
  gFields :: Proxy f -> ([(Key, Value)], [Text])

class GSum (f :: Type -> Type) where
  gSumVariants :: Proxy f -> [Value]

instance GSchema f => GSchema (D1 d f) where
  gSchema _ = gSchema (Proxy @f)

instance (GFields f, Constructor c) => GSchema (C1 c f) where
  gSchema _ =
    let (props, reqs) = gFields (Proxy @f)
     in if null props
          then object ["type" .= ("string" :: Text), "const" .= T.pack (conName (undefined :: C1 c f ()))]
          else
            object
              [ "type" .= ("object" :: Text)
              , "properties" .= object [k .= v | (k, v) <- props]
              , "required" .= reqs
              , "additionalProperties" .= True
              ]

instance (GSum a, GSum b) => GSchema (a :+: b) where
  gSchema _ = object ["oneOf" .= (gSumVariants (Proxy @a) <> gSumVariants (Proxy @b))]

instance (GSum a, GSum b) => GSum (a :+: b) where
  gSumVariants _ = gSumVariants (Proxy @a) <> gSumVariants (Proxy @b)

instance (GFields f, Constructor c) => GSum (C1 c f) where
  gSumVariants _ =
    let tag = T.pack (conName (undefined :: C1 c f ()))
        (props, reqs) = gFields (Proxy @f)
     in [ if null props
            then object ["type" .= ("string" :: Text), "const" .= tag]
            else
              object
                [ "type" .= ("object" :: Text)
                , "properties" .= object (("tag" .= object ["const" .= tag]) : [k .= v | (k, v) <- props])
                , "required" .= ("tag" : reqs)
                , "additionalProperties" .= True
                ]
        ]

instance GFields U1 where
  gFields _ = ([], [])

instance (GFields a, GFields b) => GFields (a :*: b) where
  gFields _ =
    let (p1, r1) = gFields (Proxy @a)
        (p2, r2) = gFields (Proxy @b)
     in (p1 <> p2, r1 <> r2)

instance (Selector s, HasJsonSchema a) => GFields (S1 s (K1 i a)) where
  gFields _ =
    let name = selName (undefined :: S1 s (K1 i a) ())
        fieldName = if null name then "value" else T.pack name
     in ([(Key.fromText fieldName, jsonSchema @a)], [fieldName])
