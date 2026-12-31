-- | Pure monitor selection, centered window placement, and Borderless Fullscreen mode helpers (`IO 0%`).
module Ubx.Runtime.Display
  ( WindowMode (..)
  , DisplayConfig (..)
  , defaultDisplayConfig
  , MonitorRect (..)
  , parseWindowMode
  , windowModeLabel
  , toggleBorderlessMode
  , resolveTargetMonitor
  , computeCenteredWindowPos
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

data WindowMode
  = Windowed
  | FullScreenBorderless
  | FullScreenExclusive
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON WindowMode where
  toJSON = toJSON . windowModeLabel

instance FromJSON WindowMode where
  parseJSON = withText "WindowMode" $ \t ->
    case parseWindowMode t of
      Just m -> pure m
      Nothing -> pure FullScreenBorderless

parseWindowMode :: Text -> Maybe WindowMode
parseWindowMode raw = case T.toLower (T.strip raw) of
  "windowed" -> Just Windowed
  "borderless" -> Just FullScreenBorderless
  "fullscreen_borderless" -> Just FullScreenBorderless
  "exclusive" -> Just FullScreenExclusive
  "fullscreen_exclusive" -> Just FullScreenExclusive
  _ -> Nothing

windowModeLabel :: WindowMode -> Text
windowModeLabel Windowed = "windowed"
windowModeLabel FullScreenBorderless = "borderless"
windowModeLabel FullScreenExclusive = "exclusive"

toggleBorderlessMode :: WindowMode -> WindowMode
toggleBorderlessMode FullScreenBorderless = Windowed
toggleBorderlessMode _ = FullScreenBorderless

data DisplayConfig = DisplayConfig
  { dcWindowMode :: !WindowMode
  , dcMonitorIndex :: !(Maybe Int)
  , dcFallbackWidth :: !Int
  , dcFallbackHeight :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DisplayConfig
instance FromJSON DisplayConfig

defaultDisplayConfig :: DisplayConfig
defaultDisplayConfig =
  DisplayConfig
    { dcWindowMode = FullScreenBorderless
    , dcMonitorIndex = Nothing
    , dcFallbackWidth = 1920
    , dcFallbackHeight = 1080
    }

data MonitorRect = MonitorRect
  { mrIndex :: !Int
  , mrX :: !Int
  , mrY :: !Int
  , mrWidth :: !Int
  , mrHeight :: !Int
  }
  deriving stock (Eq, Show, Generic)

-- | Selects explicit monitor index if valid, else primary `(0,0)`, else first monitor.
resolveTargetMonitor :: Maybe Int -> [MonitorRect] -> Maybe MonitorRect
resolveTargetMonitor _ [] = Nothing
resolveTargetMonitor (Just idx) mons =
  case find (\m -> m.mrIndex == idx) mons of
    Just m -> Just m
    Nothing -> resolveTargetMonitor Nothing mons
resolveTargetMonitor Nothing mons =
  case find (\m -> m.mrX == 0 && m.mrY == 0) mons of
    Just m -> Just m
    Nothing -> Just (head' mons)
 where
  head' (x : _) = x
  head' [] = MonitorRect 0 0 0 1920 1080

computeCenteredWindowPos :: MonitorRect -> Int -> Int -> (Int, Int)
computeCenteredWindowPos mon winW winH =
  let x = mon.mrX + max 0 ((mon.mrWidth - winW) `div` 2)
      y = mon.mrY + max 0 ((mon.mrHeight - winH) `div` 2)
   in (x, y)
