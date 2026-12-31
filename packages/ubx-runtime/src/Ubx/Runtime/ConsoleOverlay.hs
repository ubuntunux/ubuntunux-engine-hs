-- | In-game `DebugConsoleOverlay` wired directly to `EngineCommand`/`EngineQuery` (`Phase 9-C`).
module Ubx.Runtime.ConsoleOverlay
  ( ConsoleLineLevel (..)
  , ConsoleLine (..)
  , ConsoleLabel (..)
  , ConsoleExecReport (..)
  , DebugConsoleOverlay (..)
  , newDebugConsole
  , toggleConsole
  , setConsoleOpen
  , consolePushChar
  , consoleBackspace
  , submitConsoleLine
  , executeConsoleLine
  , renderConsoleUiCommands
  )
where

import Data.Aeson (FromJSON, ToJSON, Value, eitherDecodeStrict', encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Char (isControl)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
import GHC.Generics (Generic)
import Text.Read (readMaybe)
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math (Transform (..), Vec3 (..), Vec4 (..), v3One, v3Zero)
import Ubx.Core.Schema (CommandReceipt (..), EngineCommand (..), EngineQuery (..), UiDrawCmd (..))
import Ubx.Sim.World (SimWorld (..), applyCommand, orderedEntities, queryWorld, worldStateHash)

data ConsoleLineLevel
  = ConsoleInput
  | ConsoleOutput
  | ConsoleError
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ConsoleLineLevel
instance FromJSON ConsoleLineLevel

data ConsoleLine = ConsoleLine
  { clLevel :: !ConsoleLineLevel
  , clText :: !Text
  }
  deriving stock (Eq, Show, Generic)

data ConsoleLabel = ConsoleLabel
  { clbText :: !Text
  , clbX :: !Float
  , clbY :: !Float
  , clbColorRgba :: !Vec4
  }
  deriving stock (Eq, Show, Generic)

data ConsoleExecReport = ConsoleExecReport
  { cerCommandDispatched :: !Bool
  , cerQueryDispatched :: !Bool
  , cerOk :: !Bool
  , cerOutput :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ConsoleExecReport

data DebugConsoleOverlay = DebugConsoleOverlay
  { dcoOpen :: !Bool
  , dcoInputBuf :: !Text
  , dcoHistory :: ![Text]
  , dcoLog :: ![ConsoleLine]
  }
  deriving stock (Eq, Show, Generic)

maxLogLines :: Int
maxLogLines = 64

newDebugConsole :: DebugConsoleOverlay
newDebugConsole = DebugConsoleOverlay False "" [] []

toggleConsole :: DebugConsoleOverlay -> DebugConsoleOverlay
toggleConsole c = c {dcoOpen = not c.dcoOpen}

setConsoleOpen :: Bool -> DebugConsoleOverlay -> DebugConsoleOverlay
setConsoleOpen open c = c {dcoOpen = open}

consolePushChar :: Char -> DebugConsoleOverlay -> DebugConsoleOverlay
consolePushChar ch c
  | isControl ch = c
  | otherwise = c {dcoInputBuf = T.snoc c.dcoInputBuf ch}

consoleBackspace :: DebugConsoleOverlay -> DebugConsoleOverlay
consoleBackspace c
  | T.null c.dcoInputBuf = c
  | otherwise = c {dcoInputBuf = T.init c.dcoInputBuf}

pushLog :: ConsoleLineLevel -> Text -> DebugConsoleOverlay -> DebugConsoleOverlay
pushLog lvl txt c =
  let xs = c.dcoLog <> [ConsoleLine lvl txt]
   in c {dcoLog = drop (max 0 (length xs - maxLogLines)) xs}

encodeText :: ToJSON a => a -> Text
encodeText = TE.decodeUtf8 . BL.toStrict . encode

submitConsoleLine ::
  DebugConsoleOverlay -> SimWorld -> (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
submitConsoleLine c0 w0 = executeConsoleLine c0.dcoInputBuf (c0 {dcoInputBuf = ""}) w0

executeConsoleLine ::
  Text -> DebugConsoleOverlay -> SimWorld -> (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
executeConsoleLine raw c0 w0 =
  let line = T.strip raw
   in if T.null line
        then (ConsoleExecReport False False True "", c0, w0)
        else
          let c1 = pushLog ConsoleInput ("> " <> line) (c0 {dcoHistory = c0.dcoHistory <> [line]})
              (rep, c2, w1) = dispatchInner line c1 w0
              c3 =
                if T.null rep.cerOutput
                  then c2
                  else pushLog (if rep.cerOk then ConsoleOutput else ConsoleError) rep.cerOutput c2
           in (rep, c3, w1)

errRep ::
  Text -> DebugConsoleOverlay -> SimWorld -> (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
errRep msg c w = (ConsoleExecReport False False False msg, c, w)

runCmd ::
  EngineCommand ->
  DebugConsoleOverlay ->
  SimWorld ->
  (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
runCmd cmd c w0 =
  let (receipt, w1) = applyCommand cmd w0
   in (ConsoleExecReport True False receipt.crApplied (encodeText receipt), c, w1)

runQry ::
  EngineQuery -> DebugConsoleOverlay -> SimWorld -> (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
runQry q c w = (ConsoleExecReport False True True (encodeText (queryWorld q w)), c, w)

dispatchInner ::
  Text -> DebugConsoleOverlay -> SimWorld -> (ConsoleExecReport, DebugConsoleOverlay, SimWorld)
dispatchInner line c w = case T.words line of
  [] -> (ConsoleExecReport False False True "", c, w)
  ("help" : _) ->
    ( ConsoleExecReport
        False
        False
        True
        "cmds: help, clear, world|summary, entities, inspect <idx> <gen>, tuning <grp> <key> <json>, spawn <name> [x y z], despawn <idx> <gen>, cmd <json>, query <json>"
    , c
    , w
    )
  ("clear" : _) -> (ConsoleExecReport False False True "", c {dcoLog = []}, w)
  ("world" : _) -> worldSummary c w
  ("summary" : _) -> worldSummary c w
  ("entities" : _) -> runQry ListEntities c w
  ("inspect" : iTxt : gTxt : _) ->
    case (readMaybe @Word32 (T.unpack iTxt), readMaybe @Word32 (T.unpack gTxt)) of
      (Just idx, Just gen) -> runQry (InspectEntity (mkHandle idx gen)) c w
      _ -> errRep "inspect expects integer <idx> <gen>" c w
  ("tuning" : grp : key : rest)
    | not (null rest) ->
        let valTxt = T.unwords rest
         in case eitherDecodeStrict' @Value (TE.encodeUtf8 valTxt) of
              Right val -> runCmd (SetTuningParam (grp <> "." <> key) val) c w
              Left err -> errRep ("invalid JSON value: " <> T.pack err) c w
  ("tuning" : _) -> errRep "usage: tuning <group> <key> <json_val>" c w
  ("spawn" : name : rest) ->
    let readCoord s = fromMaybe 0.0 (readMaybe @Float (T.unpack s))
        (x, y, z) = case rest of
          (sx : sy : sz : _) -> (readCoord sx, readCoord sy, readCoord sz)
          _ -> (0.0, 0.0, 0.0)
     in runCmd (SpawnActor name "" (Transform (Vec3 x y z) v3Zero v3One)) c w
  ("spawn" : _) -> errRep "usage: spawn <name> [x y z]" c w
  ("despawn" : iTxt : gTxt : _) ->
    case (readMaybe @Word32 (T.unpack iTxt), readMaybe @Word32 (T.unpack gTxt)) of
      (Just idx, Just gen) -> runCmd (DespawnActor (mkHandle idx gen)) c w
      _ -> errRep "despawn expects integer <idx> <gen>" c w
  ("cmd" : _) ->
    let jsonTxt = T.strip (T.drop 3 line)
     in case eitherDecodeStrict' @EngineCommand (TE.encodeUtf8 jsonTxt) of
          Right cmd -> runCmd cmd c w
          Left err -> errRep ("invalid EngineCommand JSON: " <> T.pack err) c w
  ("query" : _) ->
    let jsonTxt = T.strip (T.drop 5 line)
     in case eitherDecodeStrict' @EngineQuery (TE.encodeUtf8 jsonTxt) of
          Right q -> runQry q c w
          Left err -> errRep ("invalid EngineQuery JSON: " <> T.pack err) c w
  (other : _) -> errRep ("unknown console command '" <> other <> "' (try 'help')") c w
 where
  worldSummary cc ww =
    let summary =
          object
            [ "tick" .= ww.swTick
            , "entity_count" .= length (orderedEntities ww)
            , "state_hash" .= worldStateHash ww
            ]
     in (ConsoleExecReport False True True (encodeText summary), cc, ww)

renderConsoleUiCommands :: Float -> Float -> DebugConsoleOverlay -> ([UiDrawCmd], [ConsoleLabel])
renderConsoleUiCommands vpW vpH c
  | not c.dcoOpen = ([], [])
  | otherwise =
      let panelH = max 160.0 (vpH * 0.42)
          quads =
            [ UiDrawCmd (0.0, 0.0, vpW, panelH) (0.0, 0.0, 1.0, 1.0) (Vec4 0.04 0.05 0.08 0.86) Nothing 200
            , UiDrawCmd
                (0.0, panelH - 26.0, vpW, 26.0)
                (0.0, 0.0, 1.0, 1.0)
                (Vec4 0.09 0.11 0.16 0.94)
                Nothing
                201
            ]
          lineH = 18.0 :: Float
          maxRows = max 1 (floor ((panelH - 36.0) / lineH) :: Int)
          shown = drop (max 0 (length c.dcoLog - maxRows)) c.dcoLog
          rowColor ConsoleInput = Vec4 0.95 0.85 0.42 1.0
          rowColor ConsoleOutput = Vec4 0.88 0.92 0.96 1.0
          rowColor ConsoleError = Vec4 1.0 0.42 0.38 1.0
          logLabels =
            [ ConsoleLabel
                (T.take 96 entry.clText)
                10.0
                (10.0 + fromIntegral row * lineH)
                (rowColor entry.clLevel)
            | (row, entry) <- zip [0 :: Int ..] shown
            ]
          prompt = ConsoleLabel ("> " <> c.dcoInputBuf <> "_") 10.0 (panelH - 20.0) (Vec4 1.0 0.92 0.55 1.0)
       in (quads, logLabels <> [prompt])
