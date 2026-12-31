-- | Angular-constrained (`AngX/Y/Z`) 12-iteration PBD jointed ragdoll isolated in
-- `CosmeticRagdollWorld` (`Phase 8-C`, pure Haskell, `C FFI 0%`).
module Ubx.Sim.Kits.Ragdoll
  ( RagdollJointSpec (..)
  , RagdollProfile (..)
  , defaultHumanoidRagdollProfile
  , JointedRagdollNode (..)
  , JointedRagdoll (..)
  , CosmeticRagdollWorld
  , clampWhiplashImpulse
  , emptyCosmeticRagdollWorld
  , setCosmeticHeightField
  , spawnJointedRagdoll
  , stepCosmeticRagdollWorld
  , ragdollPositions
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math
  ( Mat4 (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4FromTranslation
  , mat4Mul
  , mat4MulVec4
  , safeNormalize
  , v3Add
  , v3Cross
  , v3Dot
  , v3Length
  , v3LengthSq
  , v3Scale
  , v3Sub
  )
import Ubx.Core.Schema (HeightField)
import Ubx.Sim.Kits.Anim.Skeleton
  ( AnimationPose
  , SkeletonAsset
  , evaluateSkinMatrices
  , findBoneIndex
  )
import Ubx.Sim.Kits.Spatial (mkFlatHeightField, sampleGroundHeightSafe)

maxWhiplashDv :: Float
maxWhiplashDv = 3.5

data RagdollJointSpec = RagdollJointSpec
  { rjsBoneName :: !Text
  , rjsParentBone :: !(Maybe Text)
  , rjsHalfLength :: !Float
  , rjsRadius :: !Float
  , rjsSwingLimitRad :: !Float
  , rjsTwistLimitRad :: !Float
  }
  deriving stock (Eq, Show)

newtype RagdollProfile = RagdollProfile
  { rpJoints :: [RagdollJointSpec]
  }
  deriving stock (Eq, Show)

defaultHumanoidRagdollProfile :: RagdollProfile
defaultHumanoidRagdollProfile =
  RagdollProfile
    [ RagdollJointSpec "pelvis" Nothing 0.14 0.16 0.0 0.0
    , RagdollJointSpec "chest" (Just "pelvis") 0.18 0.18 0.55 0.35
    , RagdollJointSpec "head" (Just "chest") 0.08 0.12 0.65 0.55
    , RagdollJointSpec "upper_arm_r" (Just "chest") 0.16 0.08 1.15 0.65
    , RagdollJointSpec "thigh_l" (Just "pelvis") 0.20 0.10 0.95 0.40
    ]

data JointedRagdollNode = JointedRagdollNode
  { jrnBoneName :: !Text
  , jrnParentIdx :: !(Maybe Int)
  , jrnPos :: !Vec3
  , jrnPrevPos :: !Vec3
  , jrnRestLen :: !Float
  , jrnRestDir :: !Vec3
  , jrnRadius :: !Float
  , jrnSwingLimitRad :: !Float
  , jrnTwistLimitRad :: !Float
  , jrnAsleep :: !Bool
  }
  deriving stock (Eq, Show)

newtype JointedRagdoll = JointedRagdoll
  { jrNodes :: Vector JointedRagdollNode
  }
  deriving stock (Eq, Show)

data CosmeticRagdollWorld = CosmeticRagdollWorld
  { crwHeightField :: !HeightField
  , crwRagdolls :: !(Map EntityId JointedRagdoll)
  }
  deriving stock (Eq, Show)

clampWhiplashImpulse :: Vec3 -> Vec3
clampWhiplashImpulse imp =
  let mag = v3Length imp
   in if mag > maxWhiplashDv then v3Scale (maxWhiplashDv / mag) imp else imp

emptyCosmeticRagdollWorld :: CosmeticRagdollWorld
emptyCosmeticRagdollWorld = CosmeticRagdollWorld (mkFlatHeightField 17 17 1.0 0.0) Map.empty

setCosmeticHeightField :: HeightField -> CosmeticRagdollWorld -> CosmeticRagdollWorld
setCosmeticHeightField hf w = w {crwHeightField = hf}

spawnJointedRagdoll ::
  EntityId ->
  SkeletonAsset ->
  AnimationPose ->
  Mat4 ->
  Vec3 ->
  RagdollProfile ->
  CosmeticRagdollWorld ->
  CosmeticRagdollWorld
spawnJointedRagdoll eid skel pose ownerWorld impLh profile w =
  let clampedDv = clampWhiplashImpulse impLh
      (models, _) = evaluateSkinMatrices skel pose
      dt0 = 1.0 / 60.0 :: Float
      go _ _ acc [] = reverse acc
      go idx byBone acc (spec : rest) =
        let localM =
              fromMaybe
                (mat4FromTranslation (Vec3 0.0 (0.9 + fromIntegral idx * 0.28) 0.0))
                ( findBoneIndex skel spec.rjsBoneName >>= \bi -> case drop bi models of (m : _) -> Just m; [] -> Nothing
                )
            wm = mat4Mul ownerWorld localM
            p4 = mat4MulVec4 wm (Vec4 0 0 0 1)
            wp = Vec3 p4.v4x p4.v4y p4.v4z
            dv = v3Scale (1.0 + fromIntegral idx * 0.1) clampedDv
            prevP = v3Sub wp (v3Scale dt0 dv)
            mParent = spec.rjsParentBone >>= (`Map.lookup` byBone)
            (pIdx, restLen, restDir) = case mParent of
              Just (pi', pWp) ->
                let diff = v3Sub wp pWp
                    d = max 0.08 (v3Length diff)
                    dir = let n = safeNormalize diff in if v3LengthSq n > 1e-6 then n else Vec3 0 1 0
                 in (Just pi', d, dir)
              Nothing -> (Nothing, 0.0, Vec3 0 1 0)
            node =
              JointedRagdollNode
                spec.rjsBoneName
                pIdx
                wp
                prevP
                restLen
                restDir
                (max 0.05 spec.rjsRadius)
                spec.rjsSwingLimitRad
                spec.rjsTwistLimitRad
                False
         in go (idx + 1 :: Int) (Map.insert spec.rjsBoneName (idx, wp) byBone) (node : acc) rest
      nodes = V.fromList (go 0 Map.empty [] profile.rpJoints)
   in w {crwRagdolls = Map.insert eid (JointedRagdoll nodes) w.crwRagdolls}

-- | Clamps child bone direction inside the parent's swing/twist cone limit (`AngX/Y/Z`).
clampConeDir :: Vec3 -> Vec3 -> Float -> Float -> Vec3
clampConeDir dir refDir swingLimit twistLimit =
  let maxAngle = max 0.05 (min (pi * 0.95) (swingLimit + twistLimit * 0.25))
      u = let n = safeNormalize dir in if v3LengthSq n > 1e-6 then n else refDir
      r = let n = safeNormalize refDir in if v3LengthSq n > 1e-6 then n else Vec3 0 1 0
      d = max (-1.0) (min 1.0 (v3Dot u r))
      ang = acos d
   in if ang <= maxAngle
        then u
        else
          let perp0 = v3Sub u (v3Scale d r)
              perp =
                if v3LengthSq perp0 > 1e-6
                  then safeNormalize perp0
                  else safeNormalize (v3Cross r (if abs r.v3x < 0.9 then Vec3 1 0 0 else Vec3 0 1 0))
           in safeNormalize (v3Add (v3Scale (cos maxAngle) r) (v3Scale (sin maxAngle) perp))

stepRagdoll :: HeightField -> Float -> JointedRagdoll -> JointedRagdoll
stepRagdoll hf dt (JointedRagdoll nodes0) =
  let clampedDt = min (1.0 / 30.0) (max 0.001 dt)
      damp = 0.985 :: Float
      maxStep = 0.25 :: Float
      clampFloor r (Vec3 px py pz) =
        let gy = sampleGroundHeightSafe hf px pz + r
         in Vec3 px (max gy py) pz
      integrate n
        | n.jrnAsleep = n
        | otherwise =
            let vel0 = v3Scale damp (v3Sub n.jrnPos n.jrnPrevPos)
                vLen = v3Length vel0
                vel = if vLen > maxStep then v3Scale (maxStep / vLen) vel0 else vel0
                next0 = v3Add (v3Add n.jrnPos vel) (Vec3 0 (-(9.81 * clampedDt * clampedDt)) 0)
                gy = sampleGroundHeightSafe hf next0.v3x next0.v3z + n.jrnRadius
                next =
                  if next0.v3y <= gy
                    then
                      let Vec3 x0 _ z0 = n.jrnPos
                          Vec3 x1 _ z1 = next0
                       in Vec3 (x0 + (x1 - x0) * 0.15) gy (z0 + (z1 - z0) * 0.15)
                    else next0
             in n {jrnPrevPos = n.jrnPos, jrnPos = next}
      predicted = V.map integrate nodes0
      relaxPass ns =
        foldl' relaxOne ns [0 .. V.length ns - 1]
      relaxOne ns idx = case ns V.!? idx of
        Nothing -> ns
        Just c -> case c.jrnParentIdx >>= (ns V.!?) of
          Nothing -> ns
          Just p ->
            let pIdx = fromMaybe 0 c.jrnParentIdx
                delta = v3Sub c.jrnPos p.jrnPos
                dist = max 1e-5 (v3Length delta)
                dir0 = v3Scale (1.0 / dist) delta
                dirC =
                  if c.jrnSwingLimitRad > 0.0 || c.jrnTwistLimitRad > 0.0
                    then clampConeDir dir0 c.jrnRestDir c.jrnSwingLimitRad c.jrnTwistLimitRad
                    else dir0
                targetC = v3Add p.jrnPos (v3Scale c.jrnRestLen dirC)
                corr = v3Sub targetC c.jrnPos
                cPos' = clampFloor c.jrnRadius (v3Add c.jrnPos (v3Scale 0.5 corr))
                pPos' = clampFloor p.jrnRadius (v3Sub p.jrnPos (v3Scale 0.5 corr))
             in ns V.// [(pIdx, p {jrnPos = pPos'}), (idx, c {jrnPos = cPos'})]
      solved = foldl' (\ns _ -> relaxPass ns) predicted [1 .. 12 :: Int]
      checkSleep n =
        let d = v3Sub n.jrnPos n.jrnPrevPos
            gy = sampleGroundHeightSafe hf n.jrnPos.v3x n.jrnPos.v3z + n.jrnRadius
         in n {jrnAsleep = v3LengthSq d < 1e-7 && n.jrnPos.v3y <= gy + 0.005}
   in JointedRagdoll (V.map checkSleep solved)

stepCosmeticRagdollWorld :: Float -> CosmeticRagdollWorld -> CosmeticRagdollWorld
stepCosmeticRagdollWorld dt w =
  w {crwRagdolls = Map.map (stepRagdoll w.crwHeightField dt) w.crwRagdolls}

ragdollPositions :: EntityId -> CosmeticRagdollWorld -> [Vec3]
ragdollPositions eid w =
  case Map.lookup eid w.crwRagdolls of
    Nothing -> []
    Just (JointedRagdoll ns) -> map (.jrnPos) (V.toList ns)
