-- | Pure 2-pass UI layout, rounded ClipMask, 9-slice, gamepad/mouse focus & queryUiTree (`Phase 5`).
module Ubx.Sim.Kits.UiCore
  ( UiRect (..)
  , SizeSpec (..)
  , LayoutDir (..)
  , ClipMask (..)
  , NineSliceSpec (..)
  , UiFocusDir (..)
  , UiPointerAction (..)
  , UiPointerState (..)
  , emptyUiPointerState
  , UiNode (..)
  , UiTree (..)
  , LaidOutNode (..)
  , UiQueryNode (..)
  , intersectRect
  , clampClipMask
  , layoutUiTree
  , moveUiFocus
  , hitTestUi
  , pointerMoveUi
  , pointerDownUi
  , pointerUpUi
  , queryUiTree
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)

data UiRect = UiRect
  { urX :: !Float
  , urY :: !Float
  , urW :: !Float
  , urH :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UiRect
instance FromJSON UiRect

data SizeSpec
  = SizeFixed !Float
  | SizeFlex !Float
  | SizeFill
  | SizeWrap
  deriving stock (Eq, Show, Generic)

instance ToJSON SizeSpec
instance FromJSON SizeSpec

data LayoutDir = DirRow | DirCol
  deriving stock (Eq, Show, Generic)

instance ToJSON LayoutDir
instance FromJSON LayoutDir

data ClipMask = ClipMask
  { cmRect :: !UiRect
  , cmCornerRadius :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ClipMask
instance FromJSON ClipMask

data NineSliceSpec = NineSliceSpec
  { nsLeft :: !Float
  , nsRight :: !Float
  , nsTop :: !Float
  , nsBottom :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NineSliceSpec
instance FromJSON NineSliceSpec

data UiFocusDir = FocusLeft | FocusRight | FocusUp | FocusDown
  deriving stock (Eq, Show, Generic)

data UiPointerAction
  = PointerNone
  | PointerHovered !Text
  | PointerPressed !Text
  | PointerClicked !Text
  deriving stock (Eq, Show, Generic)

instance ToJSON UiPointerAction
instance FromJSON UiPointerAction

data UiPointerState = UiPointerState
  { upsHoveredId :: !(Maybe Text)
  , upsPressedId :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

emptyUiPointerState :: UiPointerState
emptyUiPointerState = UiPointerState Nothing Nothing

data UiNode = UiNode
  { unId :: !Text
  , unLabel :: !Text
  , unWidth :: !SizeSpec
  , unHeight :: !SizeSpec
  , unPadding :: !Float
  , unGap :: !Float
  , unDir :: !LayoutDir
  , unCornerRadius :: !Float
  , unNineSlice :: !(Maybe NineSliceSpec)
  , unFocusable :: !Bool
  , unClipChildren :: !Bool
  , unChildren :: ![UiNode]
  }
  deriving stock (Eq, Show, Generic)

data UiTree = UiTree
  { utRoot :: !UiNode
  , utFocusedId :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

data LaidOutNode = LaidOutNode
  { lonId :: !Text
  , lonLabel :: !Text
  , lonRect :: !UiRect
  , lonClip :: !ClipMask
  , lonFocused :: !Bool
  , lonFocusable :: !Bool
  , lonHasNineSlice :: !Bool
  , lonChildren :: ![LaidOutNode]
  }
  deriving stock (Eq, Show, Generic)

data UiQueryNode = UiQueryNode
  { uqnId :: !Text
  , uqnLabel :: !Text
  , uqnBounds :: !UiRect
  , uqnClipCornerRadius :: !Float
  , uqnFocused :: !Bool
  , uqnVisible :: !Bool
  , uqnHasNineSlice :: !Bool
  , uqnChildren :: ![UiQueryNode]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UiQueryNode
instance FromJSON UiQueryNode

intersectRect :: UiRect -> UiRect -> UiRect
intersectRect a b =
  let x0 = max a.urX b.urX
      y0 = max a.urY b.urY
      x1 = min (a.urX + a.urW) (b.urX + b.urW)
      y1 = min (a.urY + a.urH) (b.urY + b.urH)
   in UiRect x0 y0 (max 0 (x1 - x0)) (max 0 (y1 - y0))

clampClipMask :: ClipMask -> UiRect -> Float -> ClipMask
clampClipMask parent r rad =
  let clipped = intersectRect parent.cmRect r
      effRad = max parent.cmCornerRadius rad
   in ClipMask clipped effRad

-- | 2-pass layout: Pass 1 measures intrinsic sizes; Pass 2 places children & propagates rounded ClipMask.
layoutUiTree :: UiRect -> UiTree -> LaidOutNode
layoutUiTree viewport tree =
  let rootClip = ClipMask viewport 0
   in placeNode tree.utFocusedId rootClip viewport tree.utRoot
 where
  measureNode :: UiNode -> (Float, Float)
  measureNode n =
    let childSizes = map measureNode n.unChildren
        gaps = if length n.unChildren > 1 then n.unGap * fromIntegral (length n.unChildren - 1) else 0
        (cw, ch) = case n.unDir of
          DirRow -> (sum (map fst childSizes) + gaps, maximum (0 : map snd childSizes))
          DirCol -> (maximum (0 : map fst childSizes), sum (map snd childSizes) + gaps)
        w = case n.unWidth of
          SizeFixed x -> x
          _ -> cw + n.unPadding * 2
        h = case n.unHeight of
          SizeFixed y -> y
          _ -> ch + n.unPadding * 2
     in (w, h)

  placeNode :: Maybe Text -> ClipMask -> UiRect -> UiNode -> LaidOutNode
  placeNode foc parentClip rect n =
    let effClip =
          if n.unClipChildren
            then clampClipMask parentClip rect n.unCornerRadius
            else parentClip
        inner =
          UiRect
            (rect.urX + n.unPadding)
            (rect.urY + n.unPadding)
            (max 0 (rect.urW - n.unPadding * 2))
            (max 0 (rect.urH - n.unPadding * 2))
        placedKids = layoutChildren foc effClip inner n.unDir n.unGap n.unChildren
     in LaidOutNode
          { lonId = n.unId
          , lonLabel = n.unLabel
          , lonRect = rect
          , lonClip = effClip
          , lonFocused = foc == Just n.unId
          , lonFocusable = n.unFocusable
          , lonHasNineSlice = case n.unNineSlice of Just _ -> True; Nothing -> False
          , lonChildren = placedKids
          }

  layoutChildren ::
    Maybe Text -> ClipMask -> UiRect -> LayoutDir -> Float -> [UiNode] -> [LaidOutNode]
  layoutChildren _ _ _ _ _ [] = []
  layoutChildren foc clip inner dir gap kids =
    let totalGap = gap * fromIntegral (max 0 (length kids - 1))
        available = max 0 ((case dir of DirRow -> inner.urW; DirCol -> inner.urH) - totalGap)
        sizeOf k =
          let (mw, mh) = measureNode k
              spec = case dir of DirRow -> k.unWidth; DirCol -> k.unHeight
           in case spec of
                SizeFixed v -> (v, 0)
                SizeWrap -> (case dir of DirRow -> mw; DirCol -> mh, 0)
                SizeFill -> (0, 1)
                SizeFlex f -> (0, max 0.01 f)
        specs = map sizeOf kids
        fixedSum = sum (map fst specs)
        flexSum = sum (map snd specs)
        remSpace = max 0 (available - fixedSum)
        assign (fx, fl) = if fl > 0 && flexSum > 0 then remSpace * (fl / flexSum) else fx
        mains = map assign specs
        go _ [] = []
        go cursor ((k, m) : rest) =
          let kRect = case dir of
                DirRow -> UiRect cursor inner.urY m inner.urH
                DirCol -> UiRect inner.urX cursor inner.urW m
           in placeNode foc clip kRect k : go (cursor + m + gap) rest
        start = case dir of DirRow -> inner.urX; DirCol -> inner.urY
     in go start (zip kids mains)

flattenFocusables :: LaidOutNode -> [LaidOutNode]
flattenFocusables n =
  [n | n.lonFocusable] <> concatMap flattenFocusables n.lonChildren

-- | Moves focus to the nearest focusable widget in the requested direction (gamepad navigation).
moveUiFocus :: UiRect -> UiFocusDir -> UiTree -> UiTree
moveUiFocus viewport dir tree =
  let laid = layoutUiTree viewport tree
      cands = flattenFocusables laid
   in case (tree.utFocusedId, cands) of
        (Nothing, c : _) -> tree {utFocusedId = Just c.lonId}
        (_, []) -> tree
        (Just curId, _) ->
          let curM = case filter (\c -> c.lonId == curId) cands of
                (x : _) -> Just x
                [] -> Nothing
           in case curM of
                Nothing -> tree {utFocusedId = Just (headId cands)}
                Just cur ->
                  let (cx, cy) = centerOf cur.lonRect
                      valid c =
                        let (ox, oy) = centerOf c.lonRect
                         in c.lonId /= curId && case dir of
                              FocusLeft -> ox < cx - 0.5
                              FocusRight -> ox > cx + 0.5
                              FocusUp -> oy < cy - 0.5
                              FocusDown -> oy > cy + 0.5
                      dist2 c =
                        let (ox, oy) = centerOf c.lonRect
                            dx = ox - cx
                            dy = oy - cy
                         in dx * dx + dy * dy
                      matching = filter valid cands
                   in case matching of
                        [] -> tree
                        (m0 : ms) ->
                          let best = foldl (\a b -> if dist2 b < dist2 a then b else a) m0 ms
                           in tree {utFocusedId = Just best.lonId}
 where
  centerOf r = (r.urX + r.urW * 0.5, r.urY + r.urH * 0.5)
  headId (x : _) = x.lonId
  headId [] = fromMaybe "" tree.utFocusedId

hitTestUi :: UiRect -> Float -> Float -> UiTree -> Maybe Text
hitTestUi viewport px py tree =
  let laid = layoutUiTree viewport tree
      inRect r = px >= r.urX && px <= r.urX + r.urW && py >= r.urY && py <= r.urY + r.urH
      go n =
        case foldl (\acc k -> case acc of Just _ -> acc; Nothing -> go k) Nothing (reverse n.lonChildren) of
          Just hit -> Just hit
          Nothing -> if n.lonFocusable && inRect n.lonRect then Just n.lonId else Nothing
   in go laid

pointerMoveUi ::
  UiRect -> Float -> Float -> UiTree -> UiPointerState -> (Maybe Text, UiPointerState)
pointerMoveUi viewport px py tree st =
  let hit = hitTestUi viewport px py tree
   in (hit, st {upsHoveredId = hit})

pointerDownUi ::
  UiRect -> Float -> Float -> UiTree -> UiPointerState -> (Maybe Text, UiPointerState)
pointerDownUi viewport px py tree st =
  let (hit, st1) = pointerMoveUi viewport px py tree st
   in (hit, st1 {upsPressedId = hit})

pointerUpUi ::
  UiRect ->
  Float ->
  Float ->
  UiTree ->
  UiPointerState ->
  (UiPointerAction, UiTree, UiPointerState)
pointerUpUi viewport px py tree st =
  let (hit, st1) = pointerMoveUi viewport px py tree st
      st2 = st1 {upsPressedId = Nothing}
   in case (st.upsPressedId, hit) of
        (Just p, Just h) | p == h -> (PointerClicked h, tree {utFocusedId = Just h}, st2)
        (_, Just h) -> (PointerHovered h, tree, st2)
        _ -> (PointerNone, tree, st2)

queryUiTree :: UiRect -> UiTree -> UiQueryNode
queryUiTree viewport tree = toQ (layoutUiTree viewport tree)
 where
  toQ n =
    UiQueryNode
      { uqnId = n.lonId
      , uqnLabel = n.lonLabel
      , uqnBounds = n.lonRect
      , uqnClipCornerRadius = n.lonClip.cmCornerRadius
      , uqnFocused = n.lonFocused
      , uqnVisible = n.lonClip.cmRect.urW > 0 && n.lonClip.cmRect.urH > 0
      , uqnHasNineSlice = n.lonHasNineSlice
      , uqnChildren = map toQ n.lonChildren
      }
