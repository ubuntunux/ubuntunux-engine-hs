-- | Runtime `.scene` / `.hfield` / `.model` / `.matinst` loader purely over `VirtualAssetIo`
-- with `HotReloadBridge` dirty-path reload tracking (`Phase 7-F`, zero direct `System.IO` reads).
module Ubx.Runtime.SceneLoader
  ( LoadedSceneActor (..)
  , LoadedSceneRuntime (..)
  , loadSceneFromVfs
  , reloadSceneIfDirty
  , sceneMeshPaths
  )
where

import Data.List (nub, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math (Aabb (..), Transform (..), Vec3 (..), Vec4 (..), v3Zero)
import Ubx.Core.Schema
  ( HeightField
  , MaterialInstanceDoc (..)
  , ModelColliderRef
  , ModelDoc (..)
  , ModelSocketRef
  , SceneActorRef (..)
  , SceneDoc (..)
  , SceneLightRef
  , VirtualAssetIo (..)
  , loadHeightFieldViaVfs
  , loadMaterialInstanceViaVfs
  , loadModelDocViaVfs
  , loadSceneDocViaVfs
  )
import Ubx.Runtime.FourLane (HotReloadBridge, readReloadGeneration)
import Ubx.Sim.World (ActorMeta (..), SimWorld, despawnActor, spawnActor)

data LoadedSceneActor = LoadedSceneActor
  { lsaId :: !Text
  , lsaEntity :: !EntityId
  , lsaMeshPath :: !Text
  , lsaMaterialPath :: !Text
  , lsaAlbedoTexturePath :: !(Maybe Text)
  , lsaTransform :: !Transform
  , lsaColliders :: ![ModelColliderRef]
  , lsaSockets :: ![ModelSocketRef]
  }
  deriving stock (Eq, Show, Generic)

data LoadedSceneRuntime = LoadedSceneRuntime
  { lsrScenePath :: !Text
  , lsrSceneId :: !Text
  , lsrHeightField :: !(Maybe HeightField)
  , lsrActors :: ![LoadedSceneActor]
  , lsrLights :: ![SceneLightRef]
  , lsrTrackedPaths :: ![Text]
  , lsrReloadGeneration :: !Word64
  , lsrLastBridgeGen :: !Word64
  }
  deriving stock (Eq, Show)

normSlash :: Text -> Text
normSlash = T.replace "\\" "/"

findExistingPath :: VirtualAssetIo -> [Text] -> IO (Maybe Text)
findExistingPath _ [] = pure Nothing
findExistingPath vfs (p : ps) = do
  ok <- vfs.vioExists p
  if ok then pure (Just p) else findExistingPath vfs ps

loadSceneFromVfs ::
  VirtualAssetIo ->
  Text ->
  SimWorld ->
  IO (Either Text (LoadedSceneRuntime, SimWorld))
loadSceneFromVfs vfs scenePath world0 = do
  eDoc <- loadSceneDocViaVfs vfs scenePath
  case eDoc of
    Left err -> pure (Left ("failed to load scene '" <> scenePath <> "': " <> err))
    Right doc -> do
      (eHf, hfTracked) <- case doc.sdHfieldPath of
        Nothing -> pure (Right Nothing, [])
        Just hfp -> do
          ok <- vfs.vioExists hfp
          if not ok
            then pure (Right Nothing, [])
            else do
              res <- loadHeightFieldViaVfs vfs hfp
              pure $ case res of
                Left e -> (Left ("invalid hfield '" <> hfp <> "': " <> e), [])
                Right hf -> (Right (Just hf), [normSlash hfp])
      case eHf of
        Left err -> pure (Left err)
        Right mHf -> loadActors doc mHf (normSlash scenePath : hfTracked) world0 [] doc.sdActors
 where
  loadActors doc mHf tracked w acc [] =
    pure $
      Right
        ( LoadedSceneRuntime
            { lsrScenePath = scenePath
            , lsrSceneId = doc.sdSceneId
            , lsrHeightField = mHf
            , lsrActors = reverse acc
            , lsrLights = doc.sdLights
            , lsrTrackedPaths = sort (nub tracked)
            , lsrReloadGeneration = 0
            , lsrLastBridgeGen = 0
            }
        , w
        )
  loadActors doc mHf tracked w acc (a : as) = do
    matOk <- vfs.vioExists a.sarMaterialPath
    eMat <-
      if matOk
        then loadMaterialInstanceViaVfs vfs a.sarMaterialPath
        else pure (Right (MaterialInstanceDoc "static_pbr" Nothing (Vec4 1 1 1 1) 0.5 0.2))
    case eMat of
      Left err -> pure (Left ("invalid matinst '" <> a.sarMaterialPath <> "': " <> err))
      Right mat -> do
        let modelCandidates =
              [ "assets/models/dino_lancer_v/" <> a.sarId <> ".model"
              , "assets/models/" <> a.sarId <> ".model"
              ]
        mModelPath <- findExistingPath vfs modelCandidates
        eModel <- case mModelPath of
          Nothing -> pure (Right Nothing)
          Just mp -> fmap (fmap Just) (loadModelDocViaVfs vfs mp)
        case eModel of
          Left err -> pure (Left ("invalid model for '" <> a.sarId <> "': " <> err))
          Right mMdl -> do
            let cols = maybe [] (.mdColliders) mMdl
                socks = maybe [] (.mdSockets) mMdl
                tf = Transform a.sarPosition v3Zero (Vec3 1 1 1)
                meta =
                  ActorMeta
                    { amName = a.sarId
                    , amArchetype = fromMaybe "scene_actor" (mMdl >>= (.mdGameDataArchetypeId))
                    , amMeshPath = a.sarMeshPath
                    , amMaterialPath = a.sarMaterialPath
                    , amTexturePath = mat.midAlbedoTexture
                    , amBaseColor = mat.midBaseColor
                    , amPbrParams = Vec4 mat.midRoughness mat.midMetallic 1.0 0.0
                    , amLocalAabb = Aabb (Vec3 (-0.7) 0.0 (-0.7)) (Vec3 0.7 1.9 0.7)
                    }
                (eid, w') = spawnActor meta tf w
                actor =
                  LoadedSceneActor
                    { lsaId = a.sarId
                    , lsaEntity = eid
                    , lsaMeshPath = a.sarMeshPath
                    , lsaMaterialPath = a.sarMaterialPath
                    , lsaAlbedoTexturePath = mat.midAlbedoTexture
                    , lsaTransform = tf
                    , lsaColliders = cols
                    , lsaSockets = socks
                    }
                extra =
                  [normSlash a.sarMeshPath]
                    <> [normSlash a.sarMaterialPath | matOk]
                    <> maybe [] (\mp -> [normSlash mp]) mModelPath
            loadActors doc mHf (extra <> tracked) w' (actor : acc) as

reloadSceneIfDirty ::
  VirtualAssetIo ->
  HotReloadBridge ->
  LoadedSceneRuntime ->
  SimWorld ->
  IO (Either Text (Bool, LoadedSceneRuntime, SimWorld))
reloadSceneIfDirty vfs bridge scene world0 = do
  (gen, mPath, _) <- readReloadGeneration bridge
  if gen <= scene.lsrLastBridgeGen
    then pure (Right (False, scene, world0))
    else case mPath of
      Nothing -> pure (Right (False, scene {lsrLastBridgeGen = gen}, world0))
      Just rawEv -> do
        let evPath = normSlash rawEv
            dirty =
              any
                (\p -> p == evPath || p `T.isSuffixOf` evPath || evPath `T.isSuffixOf` p)
                scene.lsrTrackedPaths
        if not dirty
          then pure (Right (False, scene {lsrLastBridgeGen = gen}, world0))
          else do
            let worldClean = foldl' (\w act -> snd (despawnActor act.lsaEntity w)) world0 scene.lsrActors
            eReloaded <- loadSceneFromVfs vfs scene.lsrScenePath worldClean
            pure $ case eReloaded of
              Left err -> Left err
              Right (sc', w') ->
                Right
                  ( True
                  , sc'
                      { lsrReloadGeneration = scene.lsrReloadGeneration + 1
                      , lsrLastBridgeGen = gen
                      }
                  , w'
                  )

sceneMeshPaths :: LoadedSceneRuntime -> [Text]
sceneMeshPaths scene = sort (nub [a.lsaMeshPath | a <- scene.lsrActors])
