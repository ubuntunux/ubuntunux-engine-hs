module Main (main) where

import Test.Tasty
import Test.Tasty.HUnit
import Ubx.Core.Math

approxEq :: Float -> Float -> Float -> Bool
approxEq eps a b = abs (a - b) <= eps

main :: IO ()
main =
  defaultMain $
    testGroup
      "ubx-core-math"
      [ testCase "YZX euler roundtrip" $ do
          let (p, y, r) = (0.2, 0.7, -0.15)
              m = makeRotationMatrixYzx p y r
              Vec3 p' y' r' = decomposePitchYawRollYzx m
          assertBool "pitch" (approxEq 1e-4 p p')
          assertBool "yaw" (approxEq 1e-4 y y')
          assertBool "roll" (approxEq 1e-4 r r')
      , testCase "reversed-z perspective maps near->1.0 and far->0.0" $ do
          let proj = perspectiveLhReverseZVk (16.0 / 9.0) 60.0 0.1 100.0
              pNear = mat4MulVec4 proj (Vec4 0 0 0.1 1)
              pFar = mat4MulVec4 proj (Vec4 0 0 100.0 1)
          assertBool "near z == 1" (approxEq 1e-4 1.0 (pNear.v4z / pNear.v4w))
          assertBool "far z == 0" (approxEq 1e-4 0.0 (pFar.v4z / pFar.v4w))
      , testCase "camera-relative subtraction preserves precision at 100km" $ do
          let cam = Vec3D 100000.0 0.0 100000.0
              tr = Transform (Vec3 100002.5 1.0 100003.0) v3Zero v3One
              m = worldToCameraRelativeMatrix cam tr
          assertBool "rel x ~ 2.5" (approxEq 0.01 2.5 m.mCol3.v4x)
          assertBool "rel z ~ 3.0" (approxEq 0.01 3.0 m.mCol3.v4z)
      , testCase "seeded rng is deterministic" $ do
          let (a1, r1) = nextWord64 (mkRng 20261227)
              (a2, _) = nextWord64 r1
              (b1, s1) = nextWord64 (mkRng 20261227)
              (b2, _) = nextWord64 s1
          a1 @?= b1
          a2 @?= b2
          assertBool "distinct sequence" (a1 /= a2)
      , testCase "mat4Inverse recovers identity on Reversed-Z VP" $ do
          let view = lookAtLh v3Zero (Vec3 0.0 (-3.7) 12.0) (Vec3 0.0 1.0 0.0)
              proj = perspectiveLhReverseZVk (16.0 / 9.0) 52.0 0.2 160.0
              vp = mat4Mul proj view
          case mat4Inverse vp of
            Nothing -> assertFailure "VP should be invertible"
            Just invVp -> do
              let p = mat4ToColList (mat4Mul vp invVp)
                  idL = mat4ToColList mat4Identity
              assertBool "VP * invVP ~ I" (all (uncurry (approxEq 1e-3)) (zip p idL))
      , testCase "mat4Determinant and convertGltfBoneMatrixRhToLh preserve det > 0 and inverse" $ do
          let rot = makeRotationMatrixYzx 0.35 (-0.6) 0.2
              m = mat4Mul (mat4FromTranslation (Vec3 1.5 (-0.4) 2.2)) rot
              mLh = convertGltfBoneMatrixRhToLh m
              detRh = mat4Determinant m
              detLh = mat4Determinant mLh
          assertBool "detRh > 0" (approxEq 1e-4 1.0 detRh)
          assertBool "detLh == detRh" (approxEq 1e-4 detRh detLh)
          case (mat4Inverse m, mat4Inverse mLh) of
            (Just invRh, Just invLh) -> do
              let convInv = convertGltfBoneMatrixRhToLh invRh
                  diffs = zipWith (\a b -> abs (a - b)) (mat4ToColList invLh) (mat4ToColList convInv)
              assertBool "F * inv(M) * F == inv(F * M * F)" (all (< 1e-4) diffs)
            _ -> assertFailure "expected invertible bone matrix"
      , testCase "quatToMat4 matches convertGltfBoneTrsRhToLh similarity transform" $ do
          let qRh = quatNormalize (Quat 0.85 0.2 (-0.35) 0.32)
              (_, qLh, _) = convertGltfBoneTrsRhToLh (Vec3 0 0 0, qRh, Vec3 1 1 1)
              mFromQuatLh = quatToMat4 qLh
              mFromSim = convertGltfBoneMatrixRhToLh (quatToMat4 qRh)
              diffs = zipWith (\a b -> abs (a - b)) (mat4ToColList mFromQuatLh) (mat4ToColList mFromSim)
          assertBool "quatToMat4 parity" (all (< 1e-4) diffs)
      , testCase "quatSlerp endpoints and shortest-path midpoint" $ do
          let qa = quatIdentity
              qb@(Quat bw bx by bz) = quatNormalize (eulerYzxToQuat 0.0 (pi * 0.5) 0.0)
              qbNeg = Quat (-bw) (-bx) (-by) (-bz)
              s0 = quatSlerp qa qb 0.0
              s1 = quatSlerp qa qb 1.0
              sMid = quatSlerp qa qbNeg 0.5
              expected = quatNormalize (eulerYzxToQuat 0.0 (pi * 0.25) 0.0)
          assertBool "slerp t=0" (abs (quatDot s0 qa) > 0.9999)
          assertBool "slerp t=1" (abs (quatDot s1 qb) > 0.9999)
          assertBool "slerp midpoint shortest path" (abs (quatDot sMid expected) > 0.9999)
      , testCase "mat4ToQuat roundtrips quatToMat4 across all 4 Shepperd branches" $ do
          let qs =
                [ quatFromAxisAngle (Vec3 0 1 0) 0.25
                , quatFromAxisAngle (Vec3 1 0 0) pi
                , quatFromAxisAngle (Vec3 0 1 0) pi
                , quatFromAxisAngle (Vec3 0 0 1) pi
                , quatFromAxisAngle (Vec3 0.3 0.7 (-0.5)) 2.1
                ]
              check q = abs (quatDot q (mat4ToQuat (quatToMat4 q))) > 0.9995
          assertBool "all branches roundtrip" (all check qs)
          let qx = quatFromAxisAngle (Vec3 0 1 0) (pi * 0.5)
              vRot = quatRotateVec3 qx (Vec3 0 0 1)
          assertBool "90deg yaw maps +Z -> +X" (approxEq 1e-4 1.0 vRot.v3x && approxEq 1e-4 0.0 vRot.v3z)
      ]
