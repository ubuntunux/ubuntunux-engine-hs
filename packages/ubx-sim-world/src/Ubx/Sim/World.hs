{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Pure, persistent, deterministic `SimWorld` (IO 0%, GPU 0%, O(1) structural sharing snapshot).
module Ubx.Sim.World
  ( SimConfig (..)
  , defaultSimConfig
  , ActorMeta (..)
  , SimWorld (..)
  , emptySimWorld
  , registerComponent
  , spawnActor
  , despawnActor
  , getTransform
  , setTransform
  , getComponent
  , setComponent
  , orderedEntities
  , applyCommand
  , queryWorld
  , stepWorld
  , worldStateHash
  , snapshotWorld
  , restoreWorld
  , dryRunCommands
  , recordEvent
  , extractRenderPacket
  )
where

import Data.Aeson (FromJSON, Result (..), ToJSON, Value (..), encode, fromJSON, toJSON)
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids
import Ubx.Core.Math
import Ubx.Core.Schema
import Ubx.Sim.Registry

data SimConfig = SimConfig
  { scSeed :: !Word64
  , scFixedDtSec :: !Float
  }
  deriving stock (Eq, Show, Generic)

defaultSimConfig :: SimConfig
defaultSimConfig = SimConfig 20261227 (1.0 / 60.0)

data ActorMeta = ActorMeta
  { amName :: !Text
  , amArchetype :: !Text
  , amMeshPath :: !Text
  , amMaterialPath :: !Text
  , amTexturePath :: !(Maybe Text)
  , amBaseColor :: !Vec4
  , amPbrParams :: !Vec4
  , amLocalAabb :: !Aabb
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ActorMeta
instance FromJSON ActorMeta

-- | Persistent hybrid columnar world (`O(1)` clone/snapshot/restore).
data SimWorld = SimWorld
  { swConfig :: !SimConfig
  , swTick :: {-# UNPACK #-} !Word64
  , swRng :: !SeededRng
  , swEntities :: !(HandleArena EntityTag ActorMeta)
  , swTransforms :: !(IntMap Transform)
  , swPrevTransforms :: !(IntMap Transform)
  , swVelocities :: !(IntMap Vec3)
  , swComponents :: !(Map Text DynamicColumn)
  , swTuning :: !(Map Text Value)
  , swFlightRecorder :: ![FlightRecorderEntry]
  }

emptySimWorld :: SimConfig -> SimWorld
emptySimWorld cfg =
  SimWorld
    { swConfig = cfg
    , swTick = 0
    , swRng = mkRng cfg.scSeed
    , swEntities = emptyArena
    , swTransforms = IM.empty
    , swPrevTransforms = IM.empty
    , swVelocities = IM.empty
    , swComponents = Map.empty
    , swTuning = Map.empty
    , swFlightRecorder = []
    }

registerComponent :: forall a. (Typeable a, ToJSON a, FromJSON a) => Text -> SimWorld -> SimWorld
registerComponent name w = w {swComponents = registerColumn @a name w.swComponents}

defaultActorMeta :: Text -> Text -> ActorMeta
defaultActorMeta name arch =
  ActorMeta
    { amName = name
    , amArchetype = arch
    , amMeshPath = "assets/meshes/engine/unit_cube.gltf"
    , amMaterialPath = "assets/material_instances/engine/default_lit.matinst"
    , amTexturePath = Nothing
    , amBaseColor = Vec4 0.78 0.78 0.80 1.0
    , amPbrParams = Vec4 0.45 0.25 0.9 0.0
    , amLocalAabb = Aabb (Vec3 (-0.5) 0.0 (-0.5)) (Vec3 0.5 1.0 0.5)
    }

spawnActor :: ActorMeta -> Transform -> SimWorld -> (EntityId, SimWorld)
spawnActor meta tr w =
  let (eid, arena') = allocHandle meta w.swEntities
      key = fromIntegral (handleIndex eid)
      w' =
        w
          { swEntities = arena'
          , swTransforms = IM.insert key tr w.swTransforms
          , swPrevTransforms = IM.insert key tr w.swPrevTransforms
          , swVelocities = IM.insert key v3Zero w.swVelocities
          }
   in (eid, w')

despawnActor :: EntityId -> SimWorld -> (Bool, SimWorld)
despawnActor eid w =
  let (ok, arena') = freeHandle eid w.swEntities
      key = fromIntegral (handleIndex eid)
   in if ok
        then
          ( True
          , w
              { swEntities = arena'
              , swTransforms = IM.delete key w.swTransforms
              , swPrevTransforms = IM.delete key w.swPrevTransforms
              , swVelocities = IM.delete key w.swVelocities
              , swComponents = Map.map (deleteFromColumn key) w.swComponents
              }
          )
        else (False, w)

orderedEntities :: SimWorld -> [(EntityId, ActorMeta)]
orderedEntities w = orderedArenaEntries w.swEntities

getTransform :: EntityId -> SimWorld -> Maybe Transform
getTransform eid w =
  lookupHandle eid w.swEntities >> IM.lookup (fromIntegral (handleIndex eid)) w.swTransforms

setTransform :: EntityId -> Transform -> SimWorld -> SimWorld
setTransform eid tr w =
  case lookupHandle eid w.swEntities of
    Nothing -> w
    Just _ -> w {swTransforms = IM.insert (fromIntegral (handleIndex eid)) tr w.swTransforms}

getComponent :: forall a. Typeable a => Text -> EntityId -> SimWorld -> Maybe a
getComponent name eid w = do
  _ <- lookupHandle eid w.swEntities
  col <- Map.lookup name w.swComponents
  lookupTyped @a (fromIntegral (handleIndex eid)) col

setComponent :: forall a. Typeable a => Text -> EntityId -> a -> SimWorld -> SimWorld
setComponent name eid val w =
  case (lookupHandle eid w.swEntities, Map.lookup name w.swComponents) of
    (Just _, Just col) ->
      case insertTyped @a (fromIntegral (handleIndex eid)) val col of
        Right col' -> w {swComponents = Map.insert name col' w.swComponents}
        Left _ -> w
    _ -> w

applyCommand :: EngineCommand -> SimWorld -> (CommandReceipt, SimWorld)
applyCommand cmd w = case cmd of
  SpawnActor name arch tr ->
    let (eid, w') = spawnActor (defaultActorMeta name arch) tr w
     in (CommandReceipt w'.swTick True (Just eid) "spawned", w')
  DespawnActor eid ->
    let (ok, w') = despawnActor eid w
     in (CommandReceipt w'.swTick ok (Just eid) (if ok then "despawned" else "entity not found"), w')
  PatchComponent eid compName patchVal ->
    case lookupHandle eid w.swEntities of
      Nothing -> (CommandReceipt w.swTick False (Just eid) "entity not found", w)
      Just _
        | compName == "transform" ->
            let key = fromIntegral (handleIndex eid)
                cur = IM.findWithDefault identityTransform key w.swTransforms
                merged = mergeJsonPatch (toJSON cur) patchVal
             in case fromJSON @Transform merged of
                  Success tr' ->
                    ( CommandReceipt w.swTick True (Just eid) "transform patched"
                    , w {swTransforms = IM.insert key tr' w.swTransforms}
                    )
                  Error err ->
                    (CommandReceipt w.swTick False (Just eid) (T.pack err), w)
        | otherwise ->
            case Map.lookup compName w.swComponents of
              Nothing -> (CommandReceipt w.swTick False (Just eid) ("unknown component: " <> compName), w)
              Just col ->
                case patchColumnJson (fromIntegral (handleIndex eid)) patchVal col of
                  Right col' ->
                    ( CommandReceipt w.swTick True (Just eid) ("patched " <> compName)
                    , w {swComponents = Map.insert compName col' w.swComponents}
                    )
                  Left err ->
                    (CommandReceipt w.swTick False (Just eid) err, w)
  SetTuningParam k v ->
    ( CommandReceipt w.swTick True Nothing ("tuning updated: " <> k)
    , w {swTuning = Map.insert k v w.swTuning}
    )

queryWorld :: EngineQuery -> SimWorld -> QueryResponse
queryWorld q w = case q of
  ListEntities -> EntityList (map fst (orderedEntities w))
  StateHash -> StateHashResult (worldStateHash w)
  InspectEntity eid ->
    case lookupHandle eid w.swEntities of
      Nothing -> QueryNotFound "entity not found"
      Just meta ->
        let key = fromIntegral (handleIndex eid)
            tr = IM.findWithDefault identityTransform key w.swTransforms
            comps = Map.mapMaybe (columnToJson key) w.swComponents
         in EntitySnapshot (EntitySnapshotDto eid meta.amName meta.amArchetype tr comps)

stepWorld :: SimWorld -> SimWorld
stepWorld w =
  let dt = w.swConfig.scFixedDtSec
      advance key tr =
        let v = IM.findWithDefault v3Zero key w.swVelocities
         in tr {trPosition = v3Add tr.trPosition (v3Scale dt v)}
      nextTransforms = IM.mapWithKey advance w.swTransforms
   in w
        { swTick = w.swTick + 1
        , swPrevTransforms = w.swTransforms
        , swTransforms = nextTransforms
        }

worldStateHash :: SimWorld -> Text
worldStateHash w =
  let bytes =
        BL.toStrict . BB.toLazyByteString $
          BB.word64LE w.swTick
            <> BB.word64LE w.swRng.rngState
            <> foldMap encodeEntity (orderedEntities w)
            <> foldMap encodeCol (Map.toAscList w.swComponents)
            <> BB.lazyByteString (encode (canonicalizeJson (toJSON w.swTuning)))
   in blake3Hex bytes
 where
  encodeEntity (eid, meta) =
    let key = fromIntegral (handleIndex eid)
        tr = IM.findWithDefault identityTransform key w.swTransforms
        vel = IM.findWithDefault v3Zero key w.swVelocities
     in BB.word64LE (unHandle eid)
          <> BB.byteString (TE.encodeUtf8 meta.amName)
          <> BB.lazyByteString (encode (canonicalizeJson (toJSON tr)))
          <> BB.lazyByteString (encode (canonicalizeJson (toJSON vel)))
  encodeCol (name, col) = BB.byteString (columnCanonicalBytes name col)

-- | O(1) persistent structural sharing snapshot & restore.
snapshotWorld :: SimWorld -> SimWorld
snapshotWorld = id

restoreWorld :: SimWorld -> SimWorld -> SimWorld
restoreWorld snap _current = snap

-- | Executes commands against an isolated structural copy, returning receipts without mutating the source world.
dryRunCommands :: [EngineCommand] -> SimWorld -> ([CommandReceipt], SimWorld)
dryRunCommands cmds w0 =
  let go (acc, cur) c =
        let (r, cur') = applyCommand c cur
         in (r : acc, cur')
      (revReceipts, finalW) = foldl go ([], w0) cmds
   in (reverse revReceipts, finalW)

recordEvent :: Text -> Text -> SimWorld -> SimWorld
recordEvent kind msg w =
  let entry = FlightRecorderEntry w.swTick kind msg (worldStateHash w)
   in w {swFlightRecorder = take 256 (entry : w.swFlightRecorder)}

extractRenderPacket :: CameraState -> Vec4 -> SimWorld -> RenderFramePacket
extractRenderPacket cam clearColor w =
  let camPosD = v3ToD cam.camPosition
      draws =
        [ let key = fromIntegral (handleIndex eid)
              tr = IM.findWithDefault identityTransform key w.swTransforms
              prevTr = IM.findWithDefault tr key w.swPrevTransforms
           in DrawItem
                { diEntityId = eid
                , diLabel = meta.amName
                , diMeshPath = meta.amMeshPath
                , diMaterialPath = meta.amMaterialPath
                , diTexturePath = meta.amTexturePath
                , diWorldMatrix = transformToWorldMatrix tr
                , diPrevWorldMatrix = transformToWorldMatrix prevTr
                , diCameraRelativeMatrix = worldToCameraRelativeMatrix camPosD tr
                , diPrevCameraRelativeMatrix = worldToCameraRelativeMatrix camPosD prevTr
                , diBaseColorFactor = meta.amBaseColor
                , diPbrParams = meta.amPbrParams
                , diLocalAabb = meta.amLocalAabb
                }
        | (eid, meta) <- orderedEntities w
        ]
   in RenderFramePacket w.swTick (worldStateHash w) cam clearColor draws
