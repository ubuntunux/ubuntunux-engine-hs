module Ubx.Core.Schema.Protocol
  ( DiagnosticSeverity (..)
  , Diagnostic (..)
  , EngineCommand (..)
  , CommandReceipt (..)
  , EngineQuery (..)
  , EntitySnapshotDto (..)
  , QueryResponse (..)
  , FlightRecorderEntry (..)
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Ids (EntityId)
import Ubx.Core.Math (Transform)
import Ubx.Core.Schema.JsonSchema (HasJsonSchema)

data DiagnosticSeverity
  = SeverityInfo
  | SeverityWarning
  | SeverityError
  deriving stock (Eq, Ord, Show, Generic)

instance NFData DiagnosticSeverity
instance ToJSON DiagnosticSeverity
instance FromJSON DiagnosticSeverity
instance HasJsonSchema DiagnosticSeverity

data Diagnostic = Diagnostic
  { diagSeverity :: !DiagnosticSeverity
  , diagCode :: !Text
  , diagMessage :: !Text
  , diagFixHint :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance NFData Diagnostic
instance ToJSON Diagnostic
instance FromJSON Diagnostic
instance HasJsonSchema Diagnostic

data EngineCommand
  = SpawnActor
      { cmdName :: !Text
      , cmdArchetype :: !Text
      , cmdTransform :: !Transform
      }
  | DespawnActor
      { cmdEntity :: !EntityId
      }
  | PatchComponent
      { cmdEntity :: !EntityId
      , cmdComponent :: !Text
      , cmdPatch :: !Value
      }
  | SetTuningParam
      { cmdKey :: !Text
      , cmdValue :: !Value
      }
  deriving stock (Eq, Show, Generic)

instance NFData EngineCommand
instance ToJSON EngineCommand
instance FromJSON EngineCommand
instance HasJsonSchema EngineCommand

data CommandReceipt = CommandReceipt
  { crTick :: !Word64
  , crApplied :: !Bool
  , crEntity :: !(Maybe EntityId)
  , crMessage :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance NFData CommandReceipt
instance ToJSON CommandReceipt
instance FromJSON CommandReceipt
instance HasJsonSchema CommandReceipt

data EngineQuery
  = InspectEntity {qEntity :: !EntityId}
  | ListEntities
  | StateHash
  deriving stock (Eq, Show, Generic)

instance NFData EngineQuery
instance ToJSON EngineQuery
instance FromJSON EngineQuery
instance HasJsonSchema EngineQuery

data EntitySnapshotDto = EntitySnapshotDto
  { dtoEntity :: !EntityId
  , dtoName :: !Text
  , dtoArchetype :: !Text
  , dtoTransform :: !Transform
  , dtoComponents :: !(Map Text Value)
  }
  deriving stock (Eq, Show, Generic)

instance NFData EntitySnapshotDto
instance ToJSON EntitySnapshotDto
instance FromJSON EntitySnapshotDto
instance HasJsonSchema EntitySnapshotDto

data QueryResponse
  = EntitySnapshot !EntitySnapshotDto
  | EntityList ![EntityId]
  | StateHashResult !Text
  | QueryNotFound !Text
  deriving stock (Eq, Show, Generic)

instance NFData QueryResponse
instance ToJSON QueryResponse
instance FromJSON QueryResponse
instance HasJsonSchema QueryResponse

data FlightRecorderEntry = FlightRecorderEntry
  { frTick :: !Word64
  , frEventKind :: !Text
  , frMessage :: !Text
  , frStateHash :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance NFData FlightRecorderEntry
instance ToJSON FlightRecorderEntry
instance FromJSON FlightRecorderEntry
instance HasJsonSchema FlightRecorderEntry
