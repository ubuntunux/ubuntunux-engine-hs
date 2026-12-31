-- | Deterministic `Base / Add / Mul / Timed` stat modifier stack (`Phase 9-A`).
module Ubx.Sim.Kits.StatModifier
  ( ModifierOp (..)
  , StatModifier (..)
  , StatModifierStack (..)
  , emptyStatModifierStack
  , setStatBase
  , addStatModifier
  , removeStatModifierById
  , stepStatModifierTick
  , evaluateStat
  , activeModifierCount
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)

data ModifierOp
  = ModAdd
  | ModMul
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON ModifierOp
instance FromJSON ModifierOp
instance HasJsonSchema ModifierOp

data StatModifier = StatModifier
  { smId :: !Text
  , smStatKey :: !Text
  , smOp :: !ModifierOp
  , smValue :: !Float
  , smRemainingTicks :: !(Maybe Word32)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StatModifier
instance FromJSON StatModifier
instance HasJsonSchema StatModifier

data StatModifierStack = StatModifierStack
  { smsBases :: !(Map Text Float)
  , smsModifiers :: ![StatModifier]
  , smsExpiredCount :: !Word32
  }
  deriving stock (Eq, Show)

emptyStatModifierStack :: StatModifierStack
emptyStatModifierStack = StatModifierStack Map.empty [] 0

setStatBase :: Text -> Float -> StatModifierStack -> StatModifierStack
setStatBase key val st = st {smsBases = Map.insert key val st.smsBases}

removeStatModifierById :: Text -> StatModifierStack -> StatModifierStack
removeStatModifierById mid st = st {smsModifiers = filter ((/= mid) . (.smId)) st.smsModifiers}

addStatModifier :: StatModifier -> StatModifierStack -> StatModifierStack
addStatModifier m st =
  let cleaned = removeStatModifierById m.smId st
   in cleaned {smsModifiers = cleaned.smsModifiers <> [m]}

stepStatModifierTick :: StatModifierStack -> StatModifierStack
stepStatModifierTick st =
  let stepOne (kept, expired) m = case m.smRemainingTicks of
        Nothing -> (m : kept, expired)
        Just t
          | t <= 1 -> (kept, expired + 1)
          | otherwise -> (m {smRemainingTicks = Just (t - 1)} : kept, expired)
      (revKept, expDelta) = foldl' stepOne ([], 0) st.smsModifiers
   in st {smsModifiers = reverse revKept, smsExpiredCount = st.smsExpiredCount + expDelta}

evaluateStat :: Text -> StatModifierStack -> Float
evaluateStat key st =
  let base = Map.findWithDefault 0.0 key st.smsBases
      agg (addAcc, mulAcc) m
        | m.smStatKey /= key = (addAcc, mulAcc)
        | otherwise = case m.smOp of
            ModAdd -> (addAcc + m.smValue, mulAcc)
            ModMul -> (addAcc, mulAcc * (1.0 + m.smValue))
      (addSum, mulProd) = foldl' agg (0.0, 1.0) st.smsModifiers
   in (base + addSum) * mulProd

activeModifierCount :: StatModifierStack -> Int
activeModifierCount = length . (.smsModifiers)
