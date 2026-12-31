-- | Pure StoneAge-parity componentized UI widgets (`IO 0%`):
-- `ScrollView`/`Scrollbar`, `TabBar`/`TabContainer`, `PopupModal`/`ConfirmDialog`,
-- `DropdownComboBox`, `Slider`, `ToggleSwitch`, `StatusBar`, `TextBox`, `Tooltip`,
-- `ToastQueue`, `RadialWheel`, and `DeferredUiCommand`.
module Ubx.Sim.Kits.UiWidgets
  ( UiStyledQuad (..)
  , UiWidgetTheme (..)
  , defaultUiWidgetTheme
  , DeferredUiCommand (..)
  , ScrollView (..)
  , newScrollView
  , scrollByWheel
  , computeScrollbarYMetrics
  , emitScrollViewQuads
  , TabBar (..)
  , TabContainer (..)
  , newTabContainer
  , hitTestTabBar
  , emitTabBarQuads
  , PopupModal (..)
  , newPopupModal
  , openModal
  , closeModal
  , emitPopupModalQuads
  , ConfirmDialog (..)
  , Slider (..)
  , sliderNormalized
  , setSliderValue
  , emitSliderQuads
  , ToggleSwitch (..)
  , emitToggleQuads
  , DropdownComboBox (..)
  , selectedDropdownLabel
  , emitDropdownQuads
  , StatusBar (..)
  , emitStatusBarQuads
  , TextBox (..)
  , Tooltip (..)
  , ToastItem (..)
  , ToastQueue (..)
  , pushToast
  , tickToasts
  , RadialWheel (..)
  )
where

import Data.Text (Text)
import Data.Word (Word32)

data UiStyledQuad = UiStyledQuad
  { usqRectXywh :: !(Float, Float, Float, Float)
  , usqClipXyxy :: !(Float, Float, Float, Float)
  , usqSliceLrtb :: !(Float, Float, Float, Float)
  , usqUvRect :: !(Float, Float, Float, Float)
  , usqColorRgba :: !(Float, Float, Float, Float)
  , usqCornerRadiusPx :: !Float
  , usqBorderWidthPx :: !Float
  , usqMode :: !Word32
  , usqLayer :: !Int
  }
  deriving stock (Eq, Show)

data UiWidgetTheme = UiWidgetTheme
  { uwtPanelBg :: !(Float, Float, Float, Float)
  , uwtSurfaceBg :: !(Float, Float, Float, Float)
  , uwtAccent :: !(Float, Float, Float, Float)
  , uwtBorder :: !(Float, Float, Float, Float)
  , uwtTextPrimary :: !(Float, Float, Float, Float)
  , uwtTextMuted :: !(Float, Float, Float, Float)
  }
  deriving stock (Eq, Show)

defaultUiWidgetTheme :: UiWidgetTheme
defaultUiWidgetTheme =
  UiWidgetTheme
    { uwtPanelBg = (0.09, 0.11, 0.15, 0.94)
    , uwtSurfaceBg = (0.14, 0.17, 0.23, 0.96)
    , uwtAccent = (0.94, 0.72, 0.24, 1.0)
    , uwtBorder = (0.34, 0.39, 0.48, 0.85)
    , uwtTextPrimary = (0.95, 0.96, 0.98, 1.0)
    , uwtTextMuted = (0.68, 0.72, 0.80, 1.0)
    }

data DeferredUiCommand
  = UiCmdOpenModal !Text
  | UiCmdCloseModal !Text
  | UiCmdSwitchTab !Text !Int
  | UiCmdSetFloat !Text !Float
  | UiCmdSetBool !Text !Bool
  deriving stock (Eq, Show)

solidQuad ::
  (Float, Float, Float, Float) ->
  (Float, Float, Float, Float) ->
  Float ->
  Float ->
  Int ->
  UiStyledQuad
solidQuad rect col rad bw =
  UiStyledQuad rect (0, 0, 0, 0) (0, 0, 0, 0) (0, 0, 1, 1) col rad bw 0

data ScrollView = ScrollView
  { svId :: !Text
  , svViewportRect :: !(Float, Float, Float, Float)
  , svContentHeight :: !Float
  , svOffsetY :: !Float
  }
  deriving stock (Eq, Show)

newScrollView :: Text -> (Float, Float, Float, Float) -> Float -> ScrollView
newScrollView sid rect ch = ScrollView sid rect ch 0.0

maxScrollY :: ScrollView -> Float
maxScrollY sv =
  let (_, _, _, vh) = sv.svViewportRect
   in max 0.0 (sv.svContentHeight - vh)

scrollByWheel :: Float -> ScrollView -> ScrollView
scrollByWheel delta sv =
  let y' = max 0.0 (min (maxScrollY sv) (sv.svOffsetY - delta))
   in sv {svOffsetY = y'}

computeScrollbarYMetrics :: ScrollView -> (Float, Float)
computeScrollbarYMetrics sv =
  let (_, _, _, vh) = sv.svViewportRect
      ch = max vh sv.svContentHeight
      thumbH = max 24.0 (vh * (vh / ch))
      maxOff = max 1.0 (ch - vh)
      trackSpan = max 0.0 (vh - thumbH)
      thumbY = (sv.svOffsetY / maxOff) * trackSpan
   in (thumbY, thumbH)

emitScrollViewQuads :: ScrollView -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitScrollViewQuads sv th layer =
  let (vx, vy, vw, vh) = sv.svViewportRect
      (ty, thPx) = computeScrollbarYMetrics sv
      trackX = vx + vw - 10.0
   in [ solidQuad (vx, vy, vw, vh) th.uwtSurfaceBg 6.0 1.0 layer
      , solidQuad (trackX, vy + 4.0, 6.0, vh - 8.0) (0.06, 0.08, 0.11, 0.85) 3.0 0.0 (layer + 1)
      , solidQuad (trackX, vy + 4.0 + ty, 6.0, max 16.0 (thPx - 8.0)) th.uwtAccent 3.0 0.0 (layer + 2)
      ]

data TabBar = TabBar
  { tbId :: !Text
  , tbLabels :: ![Text]
  , tbActiveIndex :: !Int
  }
  deriving stock (Eq, Show)

newtype TabContainer = TabContainer
  { tcBar :: TabBar
  }
  deriving stock (Eq, Show)

newTabContainer :: Text -> [Text] -> TabContainer
newTabContainer tid labels = TabContainer (TabBar tid labels 0)

hitTestTabBar :: (Float, Float, Float, Float) -> Float -> Float -> TabContainer -> Maybe Int
hitTestTabBar (bx, by, bw, bh) x y tc
  | null tc.tcBar.tbLabels = Nothing
  | x < bx || x > bx + bw || y < by || y > by + bh = Nothing
  | otherwise =
      let w = bw / fromIntegral (length tc.tcBar.tbLabels)
          i = max 0 (min (length tc.tcBar.tbLabels - 1) (floor ((x - bx) / max 1.0 w)))
       in Just i

emitTabBarQuads :: TabBar -> (Float, Float, Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitTabBarQuads tb (bx, by, bw, bh) th layer
  | null tb.tbLabels = []
  | otherwise =
      let n = fromIntegral (length tb.tbLabels) :: Float
          tw = bw / n
       in [ solidQuad
              (bx + tw * fromIntegral i + 2.0, by, tw - 4.0, bh)
              (if i == tb.tbActiveIndex then th.uwtAccent else th.uwtSurfaceBg)
              6.0
              (if i == tb.tbActiveIndex then 0.0 else 1.0)
              layer
          | i <- [0 .. length tb.tbLabels - 1]
          ]

data PopupModal = PopupModal
  { pmId :: !Text
  , pmTitle :: !Text
  , pmRect :: !(Float, Float, Float, Float)
  , pmOpen :: !Bool
  }
  deriving stock (Eq, Show)

newPopupModal :: Text -> Text -> (Float, Float, Float, Float) -> PopupModal
newPopupModal pid title rect = PopupModal pid title rect False

openModal :: PopupModal -> PopupModal
openModal m = m {pmOpen = True}

closeModal :: PopupModal -> PopupModal
closeModal m = m {pmOpen = False}

emitPopupModalQuads :: PopupModal -> (Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitPopupModalQuads pm (vw, vh) th layer
  | not pm.pmOpen = []
  | otherwise =
      [ solidQuad (0, 0, vw, vh) (0.02, 0.03, 0.05, 0.45) 0.0 0.0 layer
      , solidQuad pm.pmRect th.uwtPanelBg 10.0 1.5 (layer + 1)
      ]

data ConfirmDialog = ConfirmDialog
  { cdModal :: !PopupModal
  , cdMessage :: !Text
  }
  deriving stock (Eq, Show)

data Slider = Slider
  { slId :: !Text
  , slMin :: !Float
  , slMax :: !Float
  , slValue :: !Float
  }
  deriving stock (Eq, Show)

sliderNormalized :: Slider -> Float
sliderNormalized s =
  let spanV = max 1e-5 (s.slMax - s.slMin)
   in max 0.0 (min 1.0 ((s.slValue - s.slMin) / spanV))

setSliderValue :: Float -> Slider -> Slider
setSliderValue v s = s {slValue = max s.slMin (min s.slMax v)}

emitSliderQuads :: Slider -> (Float, Float, Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitSliderQuads s (x, y, w, h) th layer =
  let t = sliderNormalized s
      kx = x + t * w - 7.0
   in [ solidQuad (x, y, w, h) (0.18, 0.21, 0.28, 1.0) (h * 0.5) 0.0 layer
      , solidQuad (x, y, max h (w * t), h) th.uwtAccent (h * 0.5) 0.0 (layer + 1)
      , solidQuad (kx, y - 4.0, 14.0, h + 8.0) th.uwtTextPrimary 7.0 0.0 (layer + 2)
      ]

data ToggleSwitch = ToggleSwitch
  { tsId :: !Text
  , tsEnabled :: !Bool
  }
  deriving stock (Eq, Show)

emitToggleQuads ::
  ToggleSwitch -> (Float, Float, Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitToggleQuads ts (x, y, w, h) th layer =
  let bg = if ts.tsEnabled then th.uwtAccent else (0.18, 0.21, 0.28, 1.0)
      knobX = if ts.tsEnabled then x + w - h + 3.0 else x + 3.0
   in [ solidQuad (x, y, w, h) bg (h * 0.5) 0.0 layer
      , solidQuad (knobX, y + 3.0, h - 6.0, h - 6.0) th.uwtTextPrimary ((h - 6.0) * 0.5) 0.0 (layer + 1)
      ]

data DropdownComboBox = DropdownComboBox
  { ddId :: !Text
  , ddOptions :: ![Text]
  , ddSelected :: !Int
  }
  deriving stock (Eq, Show)

selectedDropdownLabel :: DropdownComboBox -> Maybe Text
selectedDropdownLabel dd = case drop dd.ddSelected dd.ddOptions of
  (x : _) -> Just x
  [] -> Nothing

emitDropdownQuads ::
  DropdownComboBox -> (Float, Float, Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitDropdownQuads _ rect th layer =
  [solidQuad rect th.uwtSurfaceBg 6.0 1.0 layer]

data StatusBar = StatusBar
  { stbId :: !Text
  , stbRatio :: !Float
  , stbColor :: !(Float, Float, Float, Float)
  }
  deriving stock (Eq, Show)

emitStatusBarQuads ::
  StatusBar -> (Float, Float, Float, Float) -> UiWidgetTheme -> Int -> [UiStyledQuad]
emitStatusBarQuads sb (x, y, w, h) _th layer =
  let r = max 0.0 (min 1.0 sb.stbRatio)
   in [ solidQuad (x, y, w, h) (0.12, 0.14, 0.18, 0.95) (h * 0.5) 0.0 layer
      , solidQuad (x, y, max 0.0 (w * r), h) sb.stbColor (h * 0.5) 0.0 (layer + 1)
      ]

data TextBox = TextBox
  { tbValue :: !Text
  , tbPlaceholder :: !Text
  }
  deriving stock (Eq, Show)

data Tooltip = Tooltip
  { ttText :: !Text
  , ttAnchor :: !(Float, Float)
  }
  deriving stock (Eq, Show)

data ToastItem = ToastItem
  { tiMessage :: !Text
  , tiRemainingSec :: !Float
  }
  deriving stock (Eq, Show)

newtype ToastQueue = ToastQueue
  { tqItems :: [ToastItem]
  }
  deriving stock (Eq, Show)

pushToast :: Text -> Float -> ToastQueue -> ToastQueue
pushToast msg ttl (ToastQueue xs) = ToastQueue (xs <> [ToastItem msg (max 0.1 ttl)])

tickToasts :: Float -> ToastQueue -> ToastQueue
tickToasts dt (ToastQueue xs) =
  ToastQueue [it {tiRemainingSec = it.tiRemainingSec - dt} | it <- xs, it.tiRemainingSec > dt]

data RadialWheel = RadialWheel
  { rwItems :: ![Text]
  , rwSelected :: !(Maybe Int)
  }
  deriving stock (Eq, Show)
