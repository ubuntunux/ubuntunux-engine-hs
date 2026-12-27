{-# LANGUAGE RoleAnnotations #-}

module Ubx.Core.Ids.Handle
  ( Handle (..)
  , EntityTag
  , EntityId
  , WidgetTag
  , WidgetId
  , mkHandle
  , handleIndex
  , handleGen
  , HandleArena
  , emptyArena
  , allocHandle
  , lookupHandle
  , freeHandle
  , updateHandle
  , orderedArenaEntries
  , arenaSize
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)

type role Handle nominal

-- | Strongly typed generational handle packing `(gen :: Word32, index :: Word32)`.
newtype Handle a = Handle {unHandle :: Word64}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (NFData, ToJSON, FromJSON)

data EntityTag
data WidgetTag

type EntityId = Handle EntityTag
type WidgetId = Handle WidgetTag

mkHandle :: Word32 -> Word32 -> Handle a
mkHandle gen idx = Handle ((fromIntegral gen `shiftL` 32) .|. fromIntegral idx)
{-# INLINE mkHandle #-}

handleIndex :: Handle a -> Word32
handleIndex (Handle h) = fromIntegral (h .&. 0xFFFFFFFF)
{-# INLINE handleIndex #-}

handleGen :: Handle a -> Word32
handleGen (Handle h) = fromIntegral (h `shiftR` 32)
{-# INLINE handleGen #-}

-- | Deterministic generational arena with min-index free list reuse.
data HandleArena tag a = HandleArena
  { haNextIndex :: {-# UNPACK #-} !Word32
  , haFreeList :: !(Set Word32)
  , haGenerations :: !(IntMap Word32)
  , haValues :: !(IntMap a)
  }
  deriving stock (Eq, Show, Generic)

instance NFData a => NFData (HandleArena tag a)

emptyArena :: HandleArena tag a
emptyArena = HandleArena 0 Set.empty IM.empty IM.empty

allocHandle :: a -> HandleArena tag a -> (Handle tag, HandleArena tag a)
allocHandle val arena =
  let (idx, free', nextIdx) = case Set.minView arena.haFreeList of
        Just (i, rest) -> (i, rest, arena.haNextIndex)
        Nothing -> (arena.haNextIndex, Set.empty, arena.haNextIndex + 1)
      key = fromIntegral idx
      gen = IM.findWithDefault 1 key arena.haGenerations
      h = mkHandle gen idx
      arena' =
        arena
          { haNextIndex = nextIdx
          , haFreeList = free'
          , haGenerations = IM.insert key gen arena.haGenerations
          , haValues = IM.insert key val arena.haValues
          }
   in (h, arena')

lookupHandle :: Handle tag -> HandleArena tag a -> Maybe a
lookupHandle h arena =
  let key = fromIntegral (handleIndex h)
      liveGen = IM.findWithDefault 0 key arena.haGenerations
   in if liveGen == handleGen h then IM.lookup key arena.haValues else Nothing

freeHandle :: Handle tag -> HandleArena tag a -> (Bool, HandleArena tag a)
freeHandle h arena =
  let idx = handleIndex h
      key = fromIntegral idx
      liveGen = IM.findWithDefault 0 key arena.haGenerations
   in if liveGen == handleGen h && IM.member key arena.haValues
        then
          ( True
          , arena
              { haFreeList = Set.insert idx arena.haFreeList
              , haGenerations = IM.insert key (liveGen + 1) arena.haGenerations
              , haValues = IM.delete key arena.haValues
              }
          )
        else (False, arena)

updateHandle :: Handle tag -> (a -> a) -> HandleArena tag a -> HandleArena tag a
updateHandle h fn arena =
  let key = fromIntegral (handleIndex h)
      liveGen = IM.findWithDefault 0 key arena.haGenerations
   in if liveGen == handleGen h
        then arena {haValues = IM.adjust fn key arena.haValues}
        else arena

orderedArenaEntries :: HandleArena tag a -> [(Handle tag, a)]
orderedArenaEntries arena =
  [ (mkHandle (IM.findWithDefault 1 k arena.haGenerations) (fromIntegral k), v)
  | (k, v) <- IM.toAscList arena.haValues
  ]

arenaSize :: HandleArena tag a -> Int
arenaSize arena = IM.size arena.haValues
