-- | `ubx-cli phase8a-verify`: headless Blender 5.3.1 rig + 3 split shared clips + embedded clip
-- + `.model`/`.scene`/`.hfield`/`.fx`/`.scenario` round-trip through Haskell glTF skinned decoder.
module Phase8aCmd
  ( runPhase8aVerify
  )
where

import Control.Monad (unless, when)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , removeDirectoryRecursive
  )
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Ubx.Core.Math (Mat4, Vec4 (..), mat4Determinant, mat4ToColList)
import Ubx.Core.Schema
  ( AnimChannelDto (..)
  , AnimClipData (..)
  , AnimEventMarker (..)
  , BoneDefDto (..)
  , ModelColliderRef (..)
  , RiggedMeshData (..)
  , RiggedVertexData (..)
  , SkeletonData (..)
  , evaluateRestSkinMatrices
  , loadGltfAnimClipsViaVfs
  , loadGltfRiggedViaVfs
  )
import Ubx.Runtime
  ( LayerStackSummary (..)
  , LoadedSceneActor (..)
  , LoadedSceneRuntime (..)
  , inspectLayerStack
  , loadSceneFromVfs
  , openProjectVfs
  )
import Ubx.Sim.World (defaultSimConfig, emptySimWorld)

findSmokeScript :: FilePath -> IO (Maybe FilePath)
findSmokeScript projectRoot = go candidates
 where
  candidates =
    [ projectRoot
        </> "ubuntunux-engine-hs/ubuntunux_asset_manager/blender_addon_v2/tests/blender_phase8a_rig_smoke.py"
    , projectRoot </> "ubuntunux_asset_manager/blender_addon_v2/tests/blender_phase8a_rig_smoke.py"
    , "ubuntunux-engine-hs/ubuntunux_asset_manager/blender_addon_v2/tests/blender_phase8a_rig_smoke.py"
    ]
  go [] = pure Nothing
  go (p : ps) = do
    ok <- doesFileExist p
    if ok then pure (Just p) else go ps

failMsg :: T.Text -> IO a
failMsg msg = TIO.putStrLn ("PHASE 8-A FAIL: " <> msg) >> exitFailure

restSkinMaxErr :: [Mat4] -> Float
restSkinMaxErr = foldl' matErr 0.0
 where
  matErr acc m =
    let xs = mat4ToColList m
        targets = [if r == c then 1.0 else 0.0 | c <- [0 :: Int .. 3], r <- [0 :: Int .. 3]]
     in foldl' max acc (zipWith (\v t -> abs (v - t)) xs targets)

rotDeltaMax :: [AnimChannelDto] -> Float
rotDeltaMax = foldl' chDelta 0.0
 where
  chDelta acc ch = case ch.acRotationsXyzw of
    [] -> acc
    (f : rest) -> foldl' (\a q -> max a (1.0 - min 1.0 (abs (dot4 f q)))) acc rest
  dot4 (Vec4 x1 y1 z1 w1) (Vec4 x2 y2 z2 w2) = x1 * x2 + y1 * y2 + z1 * z2 + w1 * w2

runPhase8aVerify :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runPhase8aVerify projectRoot outDir _mSpirv = do
  createDirectoryIfMissing True outDir
  let layerDir = outDir </> "rig_layer"
  existsLayer <- doesDirectoryExist layerDir
  when existsLayer (removeDirectoryRecursive layerDir)

  script <-
    findSmokeScript projectRoot >>= maybe (failMsg "blender_phase8a_rig_smoke.py not found") pure
  (ec, outStr, errStr) <-
    readProcessWithExitCode
      "blender"
      ["--background", "--python", script, "--", "--out-layer", layerDir]
      ""
  case ec of
    ExitSuccess -> pure ()
    ExitFailure code ->
      failMsg $
        "blender exited "
          <> T.pack (show code)
          <> "\nstdout: "
          <> T.pack outStr
          <> "\nstderr: "
          <> T.pack errStr

  stack <- inspectLayerStack layerDir >>= either failMsg pure
  unless (length stack.lssLayerIds == 1 && stack.lssUnexpectedOverrideCount == 0) $
    failMsg ("unexpected layer stack summary: " <> T.pack (show stack))
  (vfs, _) <- openProjectVfs layerDir >>= either failMsg pure

  skinned <- loadGltfRiggedViaVfs vfs "assets/meshes/test_fighter.gltf" >>= either failMsg pure
  unless skinned.rmdHasTangents $ failMsg "test_fighter.gltf missing MikkTSpace TANGENT"
  let rigBones = length skinned.rmdSkeleton.skdBones
  unless (rigBones == 5) $ failMsg ("expected 5 bones, got " <> T.pack (show rigBones))
  let vertCount = V.length skinned.rmdVertices
      idxCount = V.length skinned.rmdIndices
  unless (vertCount > 0 && idxCount > 0) $ failMsg "decoded skinned mesh is empty"

  let maxWeightSumErr =
        V.foldl'
          ( \acc v ->
              let (w0, w1, w2, w3) = v.rvWeights
               in max acc (abs (w0 + w1 + w2 + w3 - 1.0))
          )
          0.0
          skinned.rmdVertices
      minIbmDet =
        foldl' min (1.0 / 0.0) (map (mat4Determinant . (.bdInverseBind)) skinned.rmdSkeleton.skdBones)
      (_, restSkins) = evaluateRestSkinMatrices skinned.rmdSkeleton
      maxRestSkinErr = restSkinMaxErr restSkins

  embedded <-
    loadGltfRiggedViaVfs vfs "assets/meshes/test_fighter_embedded.gltf" >>= either failMsg pure
  let embeddedCount = length embedded.rmdEmbeddedClips
  when (embeddedCount == 0) $ failMsg "test_fighter_embedded.gltf had zero embedded clips"

  let loadClip cid = do
        clips <-
          loadGltfAnimClipsViaVfs
            vfs
            ("assets/animations/" <> cid <> ".gltf")
            (Just ("assets/animations/" <> cid <> ".anim.json"))
            >>= either failMsg pure
        case clips of
          [] -> failMsg ("split clip had zero animations: " <> cid)
          (c : _) -> do
            when (null c.acdChannels) $ failMsg ("split clip had zero channels: " <> cid)
            pure c

  clipIdle <- loadClip "idle"
  clipWalk <- loadClip "walk"
  clipAtk <- loadClip "attack_heavy"
  let splitLoaded = [clipIdle.acdClipId, clipWalk.acdClipId, clipAtk.acdClipId]
      atkMarkerCount = length clipAtk.acdMarkers
      atkHasRangedHit = any (\m -> m.aemTag == "hit" && m.aemDurationSec > 0.05) clipAtk.acdMarkers
      animBoneDelta = rotDeltaMax clipAtk.acdChannels

  (loaded, _) <-
    loadSceneFromVfs vfs "assets/scenes/test_rig_arena.scene" (emptySimWorld defaultSimConfig)
      >>= either failMsg pure
  actor <- case loaded.lsrActors of
    (a : _) -> pure a
    [] -> failMsg "test_rig_arena.scene missing actor"
  let hfieldLoaded = isJust loaded.lsrHeightField
      modelColliders = length actor.lsaColliders
      hasCamCollider = any ((== "camera") . (.mcrLayer)) actor.lsaColliders
      modelSockets = length actor.lsaSockets
      ok =
        maxWeightSumErr <= 1e-3
          && minIbmDet > 0.0
          && maxRestSkinErr <= 1e-3
          && atkHasRangedHit
          && animBoneDelta >= 0.05
          && hfieldLoaded
          && modelColliders >= 2
          && hasCamCollider
          && modelSockets > 0

  let report =
        object
          [ "ok" .= ok
          , "rig_bones" .= rigBones
          , "vertices_decoded" .= vertCount
          , "indices_decoded" .= idxCount
          , "has_tangents" .= skinned.rmdHasTangents
          , "max_weight_sum_err" .= maxWeightSumErr
          , "min_ibm_determinant" .= minIbmDet
          , "max_rest_skin_err" .= maxRestSkinErr
          , "embedded_clips_count" .= embeddedCount
          , "split_clips_loaded" .= splitLoaded
          , "attack_marker_count" .= atkMarkerCount
          , "attack_has_ranged_hit" .= atkHasRangedHit
          , "animated_bone_delta" .= animBoneDelta
          , "scene_hfield_loaded" .= hfieldLoaded
          , "model_colliders" .= modelColliders
          , "model_has_camera_collider" .= hasCamCollider
          , "model_sockets" .= modelSockets
          ]
      jsonBytes = encodePretty report <> "\n"
  BL.writeFile (outDir </> "phase8a_report.json") jsonBytes
  BL8.putStr jsonBytes
  unless ok $ failMsg "one or more Phase 8-A assertions failed"
