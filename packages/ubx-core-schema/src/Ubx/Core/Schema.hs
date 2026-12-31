module Ubx.Core.Schema
  ( module Ubx.Core.Schema.JsonSchema
  , module Ubx.Core.Schema.Protocol
  , module Ubx.Core.Schema.FramePacket
  , module Ubx.Core.Schema.AssetLayer
  , module Ubx.Core.Schema.AnimDocs
  , module Ubx.Core.Schema.AssetDocs
  , module Ubx.Core.Schema.Formats
  , module Ubx.Core.Schema.Gltf
  , module Ubx.Core.Schema.GltfAnim
  , dumpCoreSchemas
  )
where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Ubx.Core.Schema.AnimDocs
import Ubx.Core.Schema.AssetDocs
import Ubx.Core.Schema.AssetLayer
import Ubx.Core.Schema.Formats
import Ubx.Core.Schema.FramePacket
import Ubx.Core.Schema.Gltf
import Ubx.Core.Schema.GltfAnim
import Ubx.Core.Schema.JsonSchema
import Ubx.Core.Schema.Protocol

dumpCoreSchemas :: Map Text Value
dumpCoreSchemas =
  Map.fromList
    [ ("EngineCommand", schemaDocument @EngineCommand "EngineCommand")
    , ("CommandReceipt", schemaDocument @CommandReceipt "CommandReceipt")
    , ("EngineQuery", schemaDocument @EngineQuery "EngineQuery")
    , ("QueryResponse", schemaDocument @QueryResponse "QueryResponse")
    , ("Diagnostic", schemaDocument @Diagnostic "Diagnostic")
    , ("FlightRecorderEntry", schemaDocument @FlightRecorderEntry "FlightRecorderEntry")
    , ("RenderFramePacket", schemaDocument @RenderFramePacket "RenderFramePacket")
    , ("OffscreenRenderTelemetry", schemaDocument @OffscreenRenderTelemetry "OffscreenRenderTelemetry")
    , ("ScreenSpaceEntityBbox", schemaDocument @ScreenSpaceEntityBbox "ScreenSpaceEntityBbox")
    , ("AssetLayerManifest", schemaDocument @AssetLayerManifest "AssetLayerManifest")
    , ("ShaderReflectArtifact", schemaDocument @ShaderReflectArtifact "ShaderReflectArtifact")
    , ("HeightField", schemaDocument @HeightField "HeightField")
    ]
