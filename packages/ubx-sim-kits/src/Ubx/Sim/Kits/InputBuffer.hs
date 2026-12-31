-- | Deterministic action input buffer queue (`Phase 9-A`).
module Ubx.Sim.Kits.InputBuffer
  ( BufferedInput (..)
  , InputBufferQueue (..)
  , mkInputBufferQueue
  , defaultInputBufferQueue
  , pushBufferedInput
  , pruneExpiredInputs
  , consumeMatchingInput
  , inputBufferLen
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (deleteBy)
import Data.Text (Text)
import Data.Word (Word64, Word8)
import GHC.Generics (Generic)

data BufferedInput = BufferedInput
  { biActionTag :: !Text
  , biIssuedTick :: !Word64
  , biExpiresAtTick :: !Word64
  , biPriority :: !Word8
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BufferedInput
instance FromJSON BufferedInput

data InputBufferQueue = InputBufferQueue
  { ibqEntries :: ![BufferedInput]
  , ibqDefaultWindowTicks :: !Word64
  }
  deriving stock (Eq, Show)

mkInputBufferQueue :: Word64 -> InputBufferQueue
mkInputBufferQueue win = InputBufferQueue [] (max 1 win)

defaultInputBufferQueue :: InputBufferQueue
defaultInputBufferQueue = mkInputBufferQueue 10

pruneExpiredInputs :: Word64 -> InputBufferQueue -> InputBufferQueue
pruneExpiredInputs curTick q =
  q {ibqEntries = [e | e <- q.ibqEntries, e.biExpiresAtTick >= curTick]}

pushBufferedInput :: Text -> Word64 -> Word8 -> InputBufferQueue -> InputBufferQueue
pushBufferedInput tag curTick prio q0 =
  let q = pruneExpiredInputs curTick q0
      entry = BufferedInput tag curTick (curTick + q.ibqDefaultWindowTicks) prio
   in q {ibqEntries = q.ibqEntries <> [entry]}

consumeMatchingInput :: Word64 -> [Text] -> InputBufferQueue -> (Maybe Text, InputBufferQueue)
consumeMatchingInput curTick allowedTags q0 =
  let q = pruneExpiredInputs curTick q0
      cands =
        [ (idx, e)
        | (idx, e) <- zip [0 :: Int ..] q.ibqEntries
        , null allowedTags || e.biActionTag `elem` allowedTags
        ]
      better (_, a) (_, b) =
        b.biPriority > a.biPriority
          || (b.biPriority == a.biPriority && b.biIssuedTick < a.biIssuedTick)
   in case cands of
        [] -> (Nothing, q)
        (first : rest) ->
          let (bestIdx, bestEntry) = foldl' (\acc x -> if better acc x then x else acc) first rest
              indexed = zip [0 :: Int ..] q.ibqEntries
              remaining = map snd (deleteBy (\(i, _) (j, _) -> i == j) (bestIdx, bestEntry) indexed)
           in (Just bestEntry.biActionTag, q {ibqEntries = remaining})

inputBufferLen :: InputBufferQueue -> Int
inputBufferLen = length . (.ibqEntries)
