-- | Compiles/loads and validates all 14 Phase 7-B shaders (6 Slang G-Buffer pairs + 2 GLSL Hi-Z compute).
module Ubx.Render.Phase7bShaders
  ( Phase7bShaderSuiteReport (..)
  , Phase7bCoreBinaries (..)
  , loadPhase7bShaderSuite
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

data Phase7bShaderSuiteReport = Phase7bShaderSuiteReport
  { p7bShadersCompiled :: !Int
  , p7bSlangModules :: ![Text]
  , p7bGlslModules :: ![Text]
  , p7bMaxPushConstantBytes :: !Int
  , p7bDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase7bShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p7bShadersCompiled
      , "slang_modules" .= r.p7bSlangModules
      , "glsl_modules" .= r.p7bGlslModules
      , "max_push_constant_bytes" .= r.p7bMaxPushConstantBytes
      , "diagnostics" .= r.p7bDiagnostics
      ]

data Phase7bCoreBinaries = Phase7bCoreBinaries
  { p7bStandard :: !ShaderBinaryPair
  , p7bFoliage :: !ShaderBinaryPair
  , p7bGenerateMinZ :: !(ByteString, Text)
  , p7bHizCull :: !(ByteString, Text)
  }

slangPairs :: [(Text, FilePath)]
slangPairs =
  [ ("gbuffer_standard", "slang/passes/gbuffer_standard.slang")
  , ("gbuffer_skinned", "slang/passes/gbuffer_skinned.slang")
  , ("gbuffer_triplanar", "slang/passes/gbuffer_triplanar.slang")
  , ("gbuffer_landscape_cdlod", "slang/passes/gbuffer_landscape_cdlod.slang")
  , ("gbuffer_foliage_wind", "slang/passes/gbuffer_foliage_wind.slang")
  , ("gbuffer_character_face", "slang/passes/gbuffer_character_face.slang")
  ]

glslComputes :: [(Text, FilePath)]
glslComputes =
  [ ("generate_min_z", "glsl/culling/generate_min_z.comp")
  , ("hiz_cull", "glsl/culling/hiz_cull.comp")
  ]

resolveReflectPath :: Maybe FilePath -> FilePath -> FilePath -> IO (Maybe FilePath)
resolveReflectPath mSpirvDir root spvName = do
  let refName = replaceExtension spvName ".reflect.json"
      cands =
        maybe [] (\d -> [d </> refName]) mSpirvDir
          <> [root </> "tmp" </> "latest" </> "cooked_shaders" </> refName]
  go cands
 where
  go [] = pure Nothing
  go (p : ps) = do
    ok <- doesFileExist p
    if ok then pure (Just p) else go ps

loadOneShader ::
  Maybe FilePath ->
  FilePath ->
  FilePath ->
  Text ->
  Maybe Text ->
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (ByteString, Text, Int))
loadOneShader mSpirvDir root relSrc stage mEp mInc spvName = do
  eSpv <- loadOrCookShaderSource mSpirvDir root relSrc stage mEp mInc spvName
  case eSpv of
    Left err -> pure (Left err)
    Right spv -> do
      mRef <- resolveReflectPath mSpirvDir root spvName
      case mRef of
        Nothing -> pure (Left ("missing reflection sidecar for " <> T.pack spvName))
        Just refPath -> do
          refBytes <- BS.readFile refPath
          pure $ do
            art <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact refBytes)
            validateShaderArtifact art spv
            let pcBytes = fromIntegral art.sraReflection.srPushConstantBytes
            Right (spv, art.sraEntryPoint, pcBytes)

loadPhase7bShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase7bShaderSuiteReport, Phase7bCoreBinaries))
loadPhase7bShaderSuite mSpirvDir root = do
  pairResults <-
    mapM
      ( \(name, relPath) -> do
          ev <-
            loadOneShader
              mSpirvDir
              root
              relPath
              "vert"
              (Just "vs_main")
              (Just "slang/common")
              (T.unpack name <> ".vert.spv")
          ef <-
            loadOneShader
              mSpirvDir
              root
              relPath
              "frag"
              (Just "fs_main")
              (Just "slang/common")
              (T.unpack name <> ".frag.spv")
          pure (name, ev, ef)
      )
      slangPairs
  compResults <-
    mapM
      ( \(name, relPath) -> do
          ec <- loadOneShader mSpirvDir root relPath "comp" Nothing Nothing (T.unpack name <> ".comp.spv")
          pure (name, ec)
      )
      glslComputes
  let pairDiags =
        [ n <> ".vert: " <> e | (n, Left e, _) <- pairResults
        ]
          <> [ n <> ".frag: " <> e | (n, _, Left e) <- pairResults
             ]
      compDiags = [n <> ".comp: " <> e | (n, Left e) <- compResults]
      diags = pairDiags <> compDiags
      okPairs = [(n, v, f) | (n, Right v, Right f) <- pairResults]
      okComps = [(n, c) | (n, Right c) <- compResults]
      allPcs =
        [pc | (_, (_, _, pc), (_, _, _)) <- okPairs]
          <> [pc | (_, (_, _, _), (_, _, pc)) <- okPairs]
          <> [pc | (_, (_, _, pc)) <- okComps]
      maxPc = if null allPcs then 0 else maximum allPcs
      compiledCount = length okPairs * 2 + length okComps
      report =
        Phase7bShaderSuiteReport
          { p7bShadersCompiled = compiledCount
          , p7bSlangModules = [n | (n, _, _) <- okPairs]
          , p7bGlslModules = [n | (n, _) <- okComps]
          , p7bMaxPushConstantBytes = maxPc
          , p7bDiagnostics = diags
          }
      findPair key = case [(v, f) | (n, v, f) <- okPairs, n == key] of
        (((vs, ve, _), (fs, fe, _)) : _) -> Right (ShaderBinaryPair key vs fs ve fe)
        [] -> Left ("missing core G-Buffer shader pair: " <> key)
      findComp key = case [c | (n, c) <- okComps, n == key] of
        ((cs, ce, _) : _) -> Right (cs, ce)
        [] -> Left ("missing core compute shader: " <> key)
  pure $
    if not (null diags) || compiledCount /= 14 || maxPc > 112
      then
        Left
          ( "Phase 7-B shader suite validation failed (count="
              <> T.pack (show compiledCount)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        stdPair <- findPair "gbuffer_standard"
        folPair <- findPair "gbuffer_foliage_wind"
        minZ <- findComp "generate_min_z"
        cull <- findComp "hiz_cull"
        Right (report, Phase7bCoreBinaries stdPair folPair minZ cull)
