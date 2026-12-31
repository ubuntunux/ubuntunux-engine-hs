-- | Generic `Startup / Active / Recovery / CancelWindow` action timeline state machine (`Phase 9-A`).
module Ubx.Sim.Kits.ActionTimeline
  ( ActionPhase (..)
  , ActionCancelWindow (..)
  , ActionTimelineDef (..)
  , ActionTimelineState (..)
  , emptyActionTimelineState
  , actionTotalTicks
  , actionPhaseAt
  , currentActionId
  , currentActionPhase
  , canCancelInto
  , tryStartOrCancelAction
  , stepActionTimelineTick
  , consumeBufferedAction
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.InputBuffer (InputBufferQueue, consumeMatchingInput)

data ActionPhase
  = ActionIdle
  | ActionStartup
  | ActionActive
  | ActionRecovery
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON ActionPhase
instance FromJSON ActionPhase
instance HasJsonSchema ActionPhase

data ActionCancelWindow = ActionCancelWindow
  { acwStartTick :: !Word32
  , acwEndTick :: !Word32
  , acwAllowedTags :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActionCancelWindow
instance FromJSON ActionCancelWindow
instance HasJsonSchema ActionCancelWindow

data ActionTimelineDef = ActionTimelineDef
  { atdId :: !Text
  , atdStartupTicks :: !Word32
  , atdActiveTicks :: !Word32
  , atdRecoveryTicks :: !Word32
  , atdCancelWindows :: ![ActionCancelWindow]
  , atdStaminaCost :: !Float
  , atdCooldownTicks :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActionTimelineDef
instance FromJSON ActionTimelineDef
instance HasJsonSchema ActionTimelineDef

data ActionTimelineState = ActionTimelineState
  { atsActiveDef :: !(Maybe ActionTimelineDef)
  , atsElapsedTicks :: !Word32
  , atsCooldowns :: !(Map Text Word64)
  , atsCancelCount :: !Word32
  }
  deriving stock (Eq, Show)

emptyActionTimelineState :: ActionTimelineState
emptyActionTimelineState = ActionTimelineState Nothing 0 Map.empty 0

actionTotalTicks :: ActionTimelineDef -> Word32
actionTotalTicks d = d.atdStartupTicks + d.atdActiveTicks + d.atdRecoveryTicks

actionPhaseAt :: ActionTimelineDef -> Word32 -> ActionPhase
actionPhaseAt d elapsed
  | elapsed < d.atdStartupTicks = ActionStartup
  | elapsed < d.atdStartupTicks + d.atdActiveTicks = ActionActive
  | elapsed < actionTotalTicks d = ActionRecovery
  | otherwise = ActionIdle

currentActionId :: ActionTimelineState -> Maybe Text
currentActionId st = (.atdId) <$> st.atsActiveDef

currentActionPhase :: ActionTimelineState -> ActionPhase
currentActionPhase st = case st.atsActiveDef of
  Nothing -> ActionIdle
  Just d -> actionPhaseAt d st.atsElapsedTicks

canCancelInto :: Text -> ActionTimelineState -> Bool
canCancelInto tag st = case st.atsActiveDef of
  Nothing -> True
  Just d
    | actionPhaseAt d st.atsElapsedTicks == ActionIdle -> True
    | otherwise ->
        any
          ( \w ->
              st.atsElapsedTicks >= w.acwStartTick
                && st.atsElapsedTicks <= w.acwEndTick
                && tag `elem` w.acwAllowedTags
          )
          d.atdCancelWindows

tryStartOrCancelAction ::
  ActionTimelineDef -> Word64 -> ActionTimelineState -> (Bool, ActionTimelineState)
tryStartOrCancelAction def curTick st =
  case Map.lookup def.atdId st.atsCooldowns of
    Just readyAt | curTick < readyAt -> (False, st)
    _ ->
      let wasActive = case st.atsActiveDef of
            Just _ -> True
            Nothing -> False
       in if wasActive && not (canCancelInto def.atdId st)
            then (False, st)
            else
              let cd' =
                    if def.atdCooldownTicks > 0
                      then Map.insert def.atdId (curTick + fromIntegral def.atdCooldownTicks) st.atsCooldowns
                      else st.atsCooldowns
                  st' =
                    st
                      { atsActiveDef = Just def
                      , atsElapsedTicks = 0
                      , atsCooldowns = cd'
                      , atsCancelCount = st.atsCancelCount + if wasActive then 1 else 0
                      }
               in (True, st')

stepActionTimelineTick :: ActionTimelineState -> (ActionPhase, ActionTimelineState)
stepActionTimelineTick st = case st.atsActiveDef of
  Nothing -> (ActionIdle, st)
  Just d ->
    let el' = st.atsElapsedTicks + 1
        p = actionPhaseAt d el'
     in if p == ActionIdle
          then (ActionIdle, st {atsActiveDef = Nothing, atsElapsedTicks = 0})
          else (p, st {atsElapsedTicks = el'})

consumeBufferedAction ::
  Map Text ActionTimelineDef ->
  Word64 ->
  InputBufferQueue ->
  ActionTimelineState ->
  (Maybe Text, InputBufferQueue, ActionTimelineState)
consumeBufferedAction defs curTick buf0 st0 =
  let allowed = [k | k <- Map.keys defs, canCancelInto k st0]
   in if null allowed
        then (Nothing, buf0, st0)
        else
          let (mTag, buf1) = consumeMatchingInput curTick allowed buf0
           in case mTag >>= (`Map.lookup` defs) of
                Nothing -> (Nothing, buf1, st0)
                Just def ->
                  let (ok, st1) = tryStartOrCancelAction def curTick st0
                   in (if ok then Just def.atdId else Nothing, buf1, st1)
