-- | High-level `NavAgent`: A* corner smoothing, `FlowField` blending, local `Boids` separation,
-- and deterministic stuck-detection tangent recovery (`Phase 9-A`).
module Ubx.Sim.Kits.NavAgent
  ( NavAgentConfig (..)
  , defaultNavAgentConfig
  , NavAgentState (..)
  , mkNavAgent
  , setNavDestination
  , stepNavAgentSteer
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word32)
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( Vec3 (..)
  , safeNormalize
  , v3Add
  , v3Length
  , v3LengthSq
  , v3Lerp
  , v3Scale
  , v3Sub
  , v3Zero
  )
import Ubx.Core.Schema (HasJsonSchema)
import Ubx.Sim.Kits.Navigation (WorldNavGrid (..), findWorldNavPath, isNavWalkable, worldToNavCell)

data NavAgentConfig = NavAgentConfig
  { nacMaxSpeedMps :: !Float
  , nacArriveRadiusM :: !Float
  , nacAvoidRadiusM :: !Float
  , nacStuckDistEpsM :: !Float
  , nacStuckTicksThreshold :: !Word32
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NavAgentConfig
instance FromJSON NavAgentConfig
instance HasJsonSchema NavAgentConfig

defaultNavAgentConfig :: NavAgentConfig
defaultNavAgentConfig = NavAgentConfig 4.5 0.45 1.1 0.015 18

data NavAgentState = NavAgentState
  { nasPosition :: !Vec3
  , nasVelocity :: !Vec3
  , nasWaypoints :: ![Vec3]
  , nasCurrentWp :: !Int
  , nasStuckTicks :: !Word32
  , nasRecoveryCount :: !Word32
  , nasConfig :: !NavAgentConfig
  , nasLastPos :: !Vec3
  }
  deriving stock (Eq, Show)

mkNavAgent :: Vec3 -> NavAgentConfig -> NavAgentState
mkNavAgent pos cfg = NavAgentState pos v3Zero [] 0 0 0 cfg pos

hasWalkableLos :: WorldNavGrid -> Vec3 -> Vec3 -> Bool
hasWalkableLos nav a b =
  let d = v3Length (v3Sub b a)
      steps = max 1 (ceiling (d / max 0.1 (nav.wngCellSizeM * 0.5)) :: Int)
      okStep i =
        let t = fromIntegral i / fromIntegral steps
            Vec3 px _ pz = v3Lerp a b t
         in isNavWalkable nav (worldToNavCell nav px pz)
   in all okStep [1 .. steps - 1]

smoothWaypoints :: WorldNavGrid -> [Vec3] -> [Vec3]
smoothWaypoints _ [] = []
smoothWaypoints _ [a] = [a]
smoothWaypoints _ [a, b] = [a, b]
smoothWaypoints nav raw = go 0
 where
  n = length raw
  at i = case drop i raw of (x : _) -> x; [] -> v3Zero
  go anchor
    | anchor + 1 >= n = [at (n - 1)]
    | otherwise =
        let cands = [c | c <- [anchor + 2 .. n - 1], hasWalkableLos nav (at anchor) (at c)]
            farthest = case reverse cands of
              (f : _) -> f
              [] -> anchor + 1
         in at anchor : go farthest

setNavDestination :: WorldNavGrid -> Vec3 -> NavAgentState -> (Bool, NavAgentState)
setNavDestination nav goal st =
  case findWorldNavPath nav st.nasPosition goal of
    Nothing -> (False, st {nasWaypoints = [], nasCurrentWp = 0})
    Just raw ->
      let smoothed = smoothWaypoints nav raw
       in (True, st {nasWaypoints = smoothed, nasCurrentWp = 0})

stepNavAgentSteer ::
  [Vec3] ->
  Maybe (VU.Vector Word32) ->
  WorldNavGrid ->
  Float ->
  NavAgentState ->
  (Vec3, NavAgentState)
stepNavAgentSteer neighbors mFlow nav dt st =
  let cfg = st.nasConfig
      Vec3 px py pz = st.nasPosition
      (desired0, wpIdx') = case drop st.nasCurrentWp st.nasWaypoints of
        (Vec3 wx _ wz : _) ->
          let toWp = Vec3 (wx - px) 0.0 (wz - pz)
              dist = v3Length toWp
           in if dist <= cfg.nacArriveRadiusM && st.nasCurrentWp + 1 < length st.nasWaypoints
                then (v3Zero, st.nasCurrentWp + 1)
                else
                  if dist > cfg.nacArriveRadiusM
                    then (v3Scale cfg.nacMaxSpeedMps (safeNormalize toWp), st.nasCurrentWp)
                    else (v3Zero, st.nasCurrentWp)
        [] -> case mFlow of
          Nothing -> (v3Zero, st.nasCurrentWp)
          Just ff ->
            let (gx, gz) = worldToNavCell nav px pz
                w = nav.wngWidth
                h = nav.wngHeight
                evalCell best (dx, dz) =
                  let nx = gx + dx
                      nz = gz + dz
                   in if (dx == 0 && dz == 0) || nx < 0 || nz < 0 || nx >= w || nz >= h
                        then best
                        else
                          let idx = nz * w + nx
                           in if idx < VU.length ff
                                then
                                  let c = ff VU.! idx
                                   in if c < fst best
                                        then (c, safeNormalize (Vec3 (fromIntegral dx) 0.0 (fromIntegral dz)))
                                        else best
                                else best
                dirs = [(dx, dz) | dz <- [-1 .. 1 :: Int], dx <- [-1 .. 1 :: Int]]
                (_, bestDir) = foldl' evalCell (maxBound :: Word32, v3Zero) dirs
             in (v3Scale cfg.nacMaxSpeedMps bestDir, st.nasCurrentWp)
      avoidR = max 0.1 cfg.nacAvoidRadiusM
      sepStep acc (Vec3 nx _ nz) =
        let d = Vec3 (px - nx) 0.0 (pz - nz)
            sepMag = v3Length d
         in if sepMag > 1e-4 && sepMag < avoidR
              then v3Add acc (v3Scale (cfg.nacMaxSpeedMps * ((avoidR - sepMag) / avoidR) / sepMag) d)
              else acc
      sep = foldl' sepStep v3Zero neighbors
      moved = v3Length (v3Sub st.nasPosition st.nasLastPos)
      (desired1, stuckTicks', recov') =
        if v3LengthSq desired0 > 0.01 && moved < cfg.nacStuckDistEpsM
          then
            let nt = st.nasStuckTicks + 1
             in if nt >= cfg.nacStuckTicksThreshold
                  then
                    let tangent = safeNormalize (Vec3 (-(desired0.v3z)) 0.0 desired0.v3x)
                     in (v3Scale cfg.nacMaxSpeedMps tangent, 0, st.nasRecoveryCount + 1)
                  else (desired0, nt, st.nasRecoveryCount)
          else (desired0, 0, st.nasRecoveryCount)
      steer0 = v3Add desired1 (v3Scale 0.65 sep)
      mag = v3Length steer0
      steer = if mag > cfg.nacMaxSpeedMps then v3Scale (cfg.nacMaxSpeedMps / mag) steer0 else steer0
      nextPos = Vec3 (px + steer.v3x * dt) py (pz + steer.v3z * dt)
   in ( steer
      , st
          { nasPosition = nextPos
          , nasVelocity = steer
          , nasCurrentWp = wpIdx'
          , nasStuckTicks = stuckTicks'
          , nasRecoveryCount = recov'
          , nasLastPos = st.nasPosition
          }
      )
