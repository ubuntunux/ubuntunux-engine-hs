-- | Pure CPU navigation: `NavGrid`, deterministic A*, `NAV_ISLAND_DETECTED`,
-- `FlowField`, and Boids steering (`ADR-008`).
module Ubx.Sim.Kits.Navigation
  ( NavGrid (..)
  , NavResult (..)
  , aStarGrid
  , detectNavIsland
  , flowDirection
  , boidsSteer
  , WorldNavGrid (..)
  , bakeNavGridFromHeightField
  , worldToNavCell
  , navCellToWorld
  , isNavWalkable
  , findWorldNavPath
  , computeFlowField
  )
where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq (..), (|>))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec3 (..), degreeToRadian, safeNormalize, v3Add, v3Scale, v3Sub)
import Ubx.Core.Schema (HeightField (..), sampleHeightBilinear)
import Ubx.Sim.Kits.Spatial (sampleHeightFieldNormal)

data NavGrid = NavGrid
  { ngWidth :: !Int
  , ngHeight :: !Int
  , ngBlocked :: !(Set (Int, Int))
  }
  deriving stock (Eq, Show, Generic)

data NavResult
  = NavPath ![(Int, Int)]
  | NavIslandDetected !Text
  deriving stock (Eq, Show, Generic)

neighbors4 :: NavGrid -> (Int, Int) -> [(Int, Int)]
neighbors4 g (x, y) =
  [ (nx, ny)
  | (dx, dy) <- [(1, 0), (-1, 0), (0, 1), (0, -1)]
  , let nx = x + dx
        ny = y + dy
  , nx >= 0 && nx < g.ngWidth && ny >= 0 && ny < g.ngHeight
  , not (Set.member (nx, ny) g.ngBlocked)
  ]

aStarGrid :: NavGrid -> (Int, Int) -> (Int, Int) -> NavResult
aStarGrid g start goal
  | Set.member goal g.ngBlocked = NavIslandDetected "NAV_ISLAND_DETECTED: goal blocked"
  | otherwise = go [(heur start, 0 :: Int, start)] (Map.singleton start 0) Map.empty Set.empty
 where
  heur (x, y) = abs (x - fst goal) + abs (y - snd goal)
  reconstruct came cur acc =
    case Map.lookup cur came of
      Nothing -> cur : acc
      Just p -> reconstruct came p (cur : acc)
  go [] _ _ _ = NavIslandDetected "NAV_ISLAND_DETECTED: unreachable target"
  go open gScore came closed =
    case sortOn (\(f, _, c) -> (f, c)) open of
      [] -> NavIslandDetected "NAV_ISLAND_DETECTED: unreachable target"
      ((_, curG, cur) : rest) ->
        if cur == goal
          then NavPath (reconstruct came cur [])
          else
            if Set.member cur closed
              then go rest gScore came closed
              else
                let closed' = Set.insert cur closed
                    step (op, gs, cm) nb =
                      let ng = curG + 1
                          old = Map.findWithDefault maxBound nb gs
                       in if ng < old
                            then ((ng + heur nb, ng, nb) : op, Map.insert nb ng gs, Map.insert nb cur cm)
                            else (op, gs, cm)
                    (open', gScore', came') = foldl' step (rest, gScore, came) (neighbors4 g cur)
                 in go open' gScore' came' closed'

detectNavIsland :: NavGrid -> (Int, Int) -> (Int, Int) -> Bool
detectNavIsland g s t = case aStarGrid g s t of
  NavIslandDetected _ -> True
  NavPath _ -> False

flowDirection :: (Int, Int) -> (Int, Int) -> Vec3
flowDirection (sx, sz) (gx, gz) =
  safeNormalize (Vec3 (fromIntegral (gx - sx)) 0 (fromIntegral (gz - sz)))

boidsSteer :: Vec3 -> [Vec3] -> Vec3
boidsSteer selfPos others
  | null others = Vec3 0 0 0
  | otherwise =
      let n = fromIntegral (length others)
          centroid = v3Scale (1.0 / n) (foldl' v3Add (Vec3 0 0 0) others)
          cohesion = safeNormalize (v3Sub centroid selfPos)
          sep =
            foldl'
              ( \acc o ->
                  let d = v3Sub selfPos o
                      len2 = d.v3x * d.v3x + d.v3z * d.v3z
                   in if len2 > 1e-4 && len2 < 9.0 then v3Add acc (v3Scale (1.0 / len2) d) else acc
              )
              (Vec3 0 0 0)
              others
       in safeNormalize (v3Add cohesion (v3Scale 0.6 sep))

data WorldNavGrid = WorldNavGrid
  { wngWidth :: !Int
  , wngHeight :: !Int
  , wngCellSizeM :: !Float
  , wngOriginX :: !Float
  , wngOriginZ :: !Float
  , wngWalkable :: !(VU.Vector Bool)
  }
  deriving stock (Eq, Show)

bakeNavGridFromHeightField :: HeightField -> Float -> WorldNavGrid
bakeNavGridFromHeightField hf maxSlopeDeg =
  let w = hf.hfWidth
      h = hf.hfHeight
      cs = max 0.05 hf.hfCellSizeM
      cosMax = cos (degreeToRadian maxSlopeDeg)
      isWalk idx =
        let ix = idx `mod` w
            iz = idx `div` w
            wx = hf.hfOriginX + fromIntegral ix * cs
            wz = hf.hfOriginZ + fromIntegral iz * cs
         in case sampleHeightBilinear hf wx wz of
              Nothing -> False
              Just _ ->
                let Vec3 _ ny _ = sampleHeightFieldNormal hf wx wz
                 in ny >= cosMax
   in WorldNavGrid w h cs hf.hfOriginX hf.hfOriginZ (VU.generate (w * h) isWalk)

worldToNavCell :: WorldNavGrid -> Float -> Float -> (Int, Int)
worldToNavCell g x z =
  let cs = max 0.05 g.wngCellSizeM
      gx = max 0 (min (g.wngWidth - 1) (floor ((x - g.wngOriginX) / cs + 0.5)))
      gz = max 0 (min (g.wngHeight - 1) (floor ((z - g.wngOriginZ) / cs + 0.5)))
   in (gx, gz)

navCellToWorld :: WorldNavGrid -> (Int, Int) -> Vec3
navCellToWorld g (gx, gz) =
  Vec3
    (g.wngOriginX + fromIntegral gx * g.wngCellSizeM)
    0.0
    (g.wngOriginZ + fromIntegral gz * g.wngCellSizeM)

isNavWalkable :: WorldNavGrid -> (Int, Int) -> Bool
isNavWalkable g (gx, gz)
  | gx < 0 || gz < 0 || gx >= g.wngWidth || gz >= g.wngHeight = False
  | otherwise =
      let idx = gz * g.wngWidth + gx
       in idx < VU.length g.wngWalkable && g.wngWalkable VU.! idx

findWorldNavPath :: WorldNavGrid -> Vec3 -> Vec3 -> Maybe [Vec3]
findWorldNavPath g (Vec3 sx _ sz) (Vec3 gx _ gz) =
  let start = worldToNavCell g sx sz
      goal = worldToNavCell g gx gz
      blocked =
        Set.fromList
          [ (ix, iz)
          | iz <- [0 .. g.wngHeight - 1]
          , ix <- [0 .. g.wngWidth - 1]
          , not (isNavWalkable g (ix, iz))
          ]
      flat = NavGrid g.wngWidth g.wngHeight blocked
   in case aStarGrid flat start goal of
        NavPath cells -> Just (map (navCellToWorld g) cells)
        NavIslandDetected _ -> Nothing

computeFlowField :: WorldNavGrid -> Vec3 -> VU.Vector Word32
computeFlowField g (Vec3 gx _ gz) =
  let w = g.wngWidth
      h = g.wngHeight
      total = w * h
      goal@(cx, cz) = worldToNavCell g gx gz
      idx (ix, iz) = iz * w + ix
      inf = maxBound :: Word32
      initCosts = VU.replicate total inf
      startQueue = if isNavWalkable g goal then Seq.singleton goal else Seq.empty
      startCosts = if isNavWalkable g goal then initCosts VU.// [(idx goal, 0)] else initCosts
      bfs costs Seq.Empty = costs
      bfs costs (cur@(qx, qz) :<| rest) =
        let curCost = costs VU.! idx cur
            nbs =
              [ (nx, nz)
              | (dx, dz) <- [(1, 0), (-1, 0), (0, 1), (0, -1)]
              , let nx = qx + dx
                    nz = qz + dz
              , isNavWalkable g (nx, nz)
              , costs VU.! idx (nx, nz) == inf
              ]
            updates = [(idx nb, curCost + 1) | nb <- nbs]
            costs' = costs VU.// updates
            queue' = foldl' (|>) rest nbs
         in bfs costs' queue'
   in if cx >= 0 && cz >= 0 && cx < w && cz < h then bfs startCosts startQueue else initCosts
