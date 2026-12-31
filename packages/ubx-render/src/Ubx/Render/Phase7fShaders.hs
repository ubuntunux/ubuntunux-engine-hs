-- | Compiles/loads and validates all 4 Phase 7-F native `1.0x` overlay Slang stages
-- (`sprite_2d.{vert,frag}`, `debug_wire.{vert,frag}`, `<= 96B` PC).
module Ubx.Render.Phase7fShaders
  ( Phase7fShaderSuiteReport (..)
  , Phase7fCoreBinaries (..)
  , loadPhase7fShaderSuite
  )
where

import Data.Aeson (ToJSON (..), eitherDecodeStrict', object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath (replaceExtension, (</>))
import Ubx.Core.Schema (ShaderReflectArtifact (..), ShaderReflectData (..), validateShaderArtifact)
import Ubx.Render.Shaders (loadOrCookShaderSource)
import Ubx.Render.Types (ShaderBinaryPair (..))

data Phase7fShaderSuiteReport = Phase7fShaderSuiteReport
  { p7fShadersCompiled :: !Int
  , p7fSlangModules :: ![Text]
  , p7fMaxPushConstantBytes :: !Int
  , p7fDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase7fShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p7fShadersCompiled
      , "slang_modules" .= r.p7fSlangModules
      , "max_push_constant_bytes" .= r.p7fMaxPushConstantBytes
      , "diagnostics" .= r.p7fDiagnostics
      ]

data Phase7fCoreBinaries = Phase7fCoreBinaries
  { p7fSprite2d :: !ShaderBinaryPair
  , p7fDebugWire :: !ShaderBinaryPair
  }

slangPairs :: [(Text, FilePath)]
slangPairs =
  [ ("sprite_2d", "slang/passes/sprite_2d.slang")
  , ("debug_wire", "slang/passes/debug_wire.slang")
  ]

resolveReflectPath :: Maybe FilePath -> FilePath -> FilePath -> IO (Maybe FilePath)
resolveReflectPath mSpirvDir root spvName =
  go
    ( maybe [] (\d -> [d </> refName]) mSpirvDir
        <> [root </> "tmp" </> "latest" </> "cooked_shaders" </> refName]
    )
 where
  refName = replaceExtension spvName ".reflect.json"
  go [] = pure Nothing
  go (p : ps) = do
    ok <- doesFileExist p
    if ok then pure (Just p) else go ps

loadOne ::
  Maybe FilePath ->
  FilePath ->
  FilePath ->
  Text ->
  Text ->
  FilePath ->
  IO (Either Text (ByteString, Text, Int))
loadOne mSpirvDir root relSrc stage ep spvName = do
  eSpv <- loadOrCookShaderSource mSpirvDir root relSrc stage (Just ep) (Just "slang/common") spvName
  case eSpv of
    Left err -> pure (Left err)
    Right spv -> do
      mRef <- resolveReflectPath mSpirvDir root spvName
      case mRef of
        Nothing -> pure (Left ("missing reflection sidecar for " <> T.pack spvName))
        Just refPath -> do
          rb <- BS.readFile refPath
          pure $ do
            art <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact rb)
            validateShaderArtifact art spv
            Right (spv, art.sraEntryPoint, fromIntegral art.sraReflection.srPushConstantBytes)

loadPhase7fShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase7fShaderSuiteReport, Phase7fCoreBinaries))
loadPhase7fShaderSuite mSpirvDir root = do
  pairRes <-
    mapM
      ( \(n, p) -> do
          ev <- loadOne mSpirvDir root p "vert" "vs_main" (T.unpack n <> ".vert.spv")
          ef <- loadOne mSpirvDir root p "frag" "fs_main" (T.unpack n <> ".frag.spv")
          pure (n, ev, ef)
      )
      slangPairs
  let diags =
        concat
          [ [n <> ".vert: " <> e | Left e <- [ev]] <> [n <> ".frag: " <> e | Left e <- [ef]]
          | (n, ev, ef) <- pairRes
          ]
      oks =
        [ (n, ShaderBinaryPair n vb fb vEp fEp, max vpc fpc)
        | (n, Right (vb, vEp, vpc), Right (fb, fEp, fpc)) <- pairRes
        ]
      allPcs = [pc | (_, _, pc) <- oks]
      maxPc = if null allPcs then 0 else maximum allPcs
      count = 2 * length oks
      report =
        Phase7fShaderSuiteReport
          { p7fShadersCompiled = count
          , p7fSlangModules = [n | (n, _, _) <- oks]
          , p7fMaxPushConstantBytes = maxPc
          , p7fDiagnostics = diags
          }
      grab k = case [p | (n, p, _) <- oks, n == k] of
        (p : _) -> Right p
        [] -> Left ("missing Phase 7-F slang pair: " <> k)
  pure $
    if not (null diags) || count /= 4 || maxPc > 96
      then
        Left
          ( "Phase 7-F shader suite validation failed (count="
              <> T.pack (show count)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        sp <- grab "sprite_2d"
        dw <- grab "debug_wire"
        Right (report, Phase7fCoreBinaries sp dw)
