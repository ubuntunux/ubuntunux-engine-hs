-- | Pure parser for StoneAge & `blender_addon_v2` `.matinst` JSON files (`IO 0%`).
module Ubx.Render.MaterialInstance
  ( ParsedMaterialInstance (..)
  , parseMaterialInstanceJson
  , toMaterialTuple
  )
where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject)
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Ubx.Core.Math (Vec4 (..))

data ParsedMaterialInstance = ParsedMaterialInstance
  { pmiAlbedoTex :: !(Maybe Text)
  , pmiNormalTex :: !(Maybe Text)
  , pmiMaterialTex :: !(Maybe Text)
  , pmiBaseColor :: !Vec4
  , pmiEmissiveColor :: !Vec4
  , pmiRoughness :: !Float
  , pmiMetallic :: !Float
  , pmiWindStrength :: !Float
  , pmiTiling :: !(Float, Float)
  , pmiShadingModel :: !Float
  }
  deriving stock (Eq, Show)

lookupTextAny :: KM.KeyMap Value -> [Text] -> Maybe Text
lookupTextAny _ [] = Nothing
lookupTextAny km (k : ks) = case KM.lookup (AK.fromText k) km of
  Just (String t) -> Just t
  _ -> lookupTextAny km ks

lookupFloatAny :: KM.KeyMap Value -> [Text] -> Float -> Float
lookupFloatAny _ [] def = def
lookupFloatAny km (k : ks) def = case KM.lookup (AK.fromText k) km of
  Just (Number n) -> realToFrac n
  _ -> lookupFloatAny km ks def

lookupVec4Any :: KM.KeyMap Value -> [Text] -> Vec4 -> Vec4
lookupVec4Any _ [] def = def
lookupVec4Any km (k : ks) def = case KM.lookup (AK.fromText k) km of
  Just (Array arr) ->
    let at i d = case arr V.!? i of
          Just (Number n) -> realToFrac n
          _ -> d
     in Vec4 (at 0 def.v4x) (at 1 def.v4y) (at 2 def.v4z) (at 3 def.v4w)
  _ -> lookupVec4Any km ks def

lookupTiling :: KM.KeyMap Value -> (Float, Float)
lookupTiling km = case KM.lookup (AK.fromText "tiling") km of
  Just (Array arr)
    | V.length arr >= 2 ->
        let at i = case arr V.!? i of
              Just (Number n) -> realToFrac n
              _ -> 1.0
         in (at 0, at 1)
  Just (Number n) -> let f = realToFrac n in (f, f)
  _ -> case KM.lookup (AK.fromText "_Tiling") km of
    Just (Number n) -> let f = realToFrac n in (f, f)
    _ -> (1.0, 1.0)

instance FromJSON ParsedMaterialInstance where
  parseJSON = withObject "ParsedMaterialInstance" $ \obj -> do
    let params = case KM.lookup (AK.fromText "parameters") obj of
          Just (Object p) -> p
          _ -> obj
        rough = case KM.lookup (AK.fromText "roughness") params of
          Just (Number n) -> realToFrac n
          _ -> 1.0 - lookupFloatAny params ["_Glossiness", "_LeafSmoothness"] 0.35
        emI = lookupFloatAny params ["emissive_intensity", "_EmissiveIntensity"] 0.0
        emRaw = lookupVec4Any params ["emissiveColor", "_EmissiveColour", "_EmissionColor"] (Vec4 0 0 0 0)
        em = Vec4 emRaw.v4x emRaw.v4y emRaw.v4z (max emRaw.v4w emI)
    pure
      ParsedMaterialInstance
        { pmiAlbedoTex = lookupTextAny params ["textureBase", "_MainTex", "_LeafTex", "layer0_albedo"]
        , pmiNormalTex = lookupTextAny params ["textureNormal", "_BumpMap", "layer0_normal"]
        , pmiMaterialTex = lookupTextAny params ["textureMaterial", "layer0_orm"]
        , pmiBaseColor = lookupVec4Any params ["baseColor", "_Color", "_BaseColour"] (Vec4 1 1 1 1)
        , pmiEmissiveColor = em
        , pmiRoughness = max 0.04 (min 1.0 rough)
        , pmiMetallic = max 0.0 (min 1.0 (lookupFloatAny params ["metallic", "_Metallic"] 0.0))
        , pmiWindStrength = lookupFloatAny params ["_wind_strength", "windStrength"] 0.0
        , pmiTiling = lookupTiling params
        , pmiShadingModel = lookupFloatAny params ["shadingModel", "shading_model"] 0.0
        }

parseMaterialInstanceJson :: ByteString -> Either Text ParsedMaterialInstance
parseMaterialInstanceJson bs = either (Left . T.pack) Right (eitherDecodeStrict' bs)

-- | Converts to the 6-`Vec4` material tuple consumed by `buildMaterialDataList`.
toMaterialTuple :: ParsedMaterialInstance -> (Vec4, Vec4, Vec4, Vec4, Vec4, Vec4)
toMaterialTuple m =
  ( m.pmiBaseColor
  , m.pmiEmissiveColor
  , Vec4 m.pmiRoughness m.pmiMetallic 1.0 m.pmiShadingModel
  , Vec4 0 1 2 0
  , Vec4 (fst m.pmiTiling) (snd m.pmiTiling) 0.25 m.pmiWindStrength
  , Vec4 0 0 0 0
  )
