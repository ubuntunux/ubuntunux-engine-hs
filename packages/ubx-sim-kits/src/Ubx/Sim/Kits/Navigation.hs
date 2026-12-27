-- | Pure CPU navigation: `NavGrid`, deterministic A*, `NAV_ISLAND_DETECTED`,
-- `FlowField`, and Boids steering (`ADR-008`).
module Ubx.Sim.Kits.Navigation
  ( NavGrid (..)
  , NavResult (..)
  , aStarGrid
  , detectNavIsland
  , flowDirection
  , boidsSteer
  )
where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec3 (..), safeNormalize, v3Add, v3Scale, v3Sub)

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
