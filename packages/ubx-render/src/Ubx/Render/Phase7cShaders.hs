-- | Compiles/loads and validates all 8+1 Phase 7-C GLSL deferred lighting shaders.
module Ubx.Render.Phase7cShaders
  ( Phase7cShaderSuiteReport (..)
  , Phase7cCoreBinaries (..)
  , loadPhase7cShaderSuite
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

data Phase7cShaderSuiteReport = Phase7cShaderSuiteReport
  { p7cShadersCompiled :: !Int
  , p7cGlslModules :: ![Text]
  , p7cMaxPushConstantBytes :: !Int
  , p7cHdrShaderReady :: !Bool
  , p7cDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase7cShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p7cShadersCompiled
      , "glsl_modules" .= r.p7cGlslModules
      , "max_push_constant_bytes" .= r.p7cMaxPushConstantBytes
      , "hdr_shader_ready" .= r.p7cHdrShaderReady
      , "diagnostics" .= r.p7cDiagnostics
      ]

data Phase7cCoreBinaries = Phase7cCoreBinaries
  { p7cDecal :: !ByteString
  , p7cGtao :: !ByteString
  , p7cSsr :: !ByteString
  , p7cSsgi :: !ByteString
  , p7cBlendCube :: !ByteString
  , p7cConvolveCube :: !ByteString
  , p7cPrefilterCube :: !ByteString
  , p7cDeferredLit :: !ByteString
  , p7cDeferredLitHdr :: !ByteString
  }

coreShaders :: [(Text, FilePath)]
coreShaders =
  [ ("deferred_decal", "glsl/lighting/deferred_decal.comp")
  , ("gtao_bent_normal", "glsl/lighting/gtao_bent_normal.comp")
  , ("ssr_trace", "glsl/lighting/ssr_trace.comp")
  , ("ssgi_trace", "glsl/lighting/ssgi_trace.comp")
  , ("blend_cube_map", "glsl/lighting/blend_cube_map.comp")
  , ("convolve_cube_map", "glsl/lighting/convolve_cube_map.comp")
  , ("prefilter_cube_map", "glsl/lighting/prefilter_cube_map.comp")
  , ("deferred_lighting", "glsl/lighting/deferred_lighting.comp")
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

loadOneComp ::
  Maybe FilePath -> FilePath -> Text -> FilePath -> IO (Text, Either Text (ByteString, Int))
loadOneComp mSpirvDir root name relPath = do
  let spvName = T.unpack name <> ".comp.spv"
  eSpv <- loadOrCookShaderSource mSpirvDir root relPath "comp" Nothing Nothing spvName
  case eSpv of
    Left err -> pure (name, Left err)
    Right spv -> do
      mRef <- resolveReflectPath mSpirvDir root spvName
      case mRef of
        Nothing -> pure (name, Left ("missing reflection sidecar for " <> T.pack spvName))
        Just refPath -> do
          rb <- BS.readFile refPath
          pure . (name,) $ do
            art <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact rb)
            validateShaderArtifact art spv
            Right (spv, fromIntegral art.sraReflection.srPushConstantBytes)

loadPhase7cShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase7cShaderSuiteReport, Phase7cCoreBinaries))
loadPhase7cShaderSuite mSpirvDir root = do
  results <- mapM (uncurry (loadOneComp mSpirvDir root)) coreShaders
  (_, hdrRes) <-
    loadOneComp mSpirvDir root "deferred_lighting_hdr" "glsl/lighting/deferred_lighting_hdr.comp"
  let diags =
        [n <> ": " <> e | (n, Left e) <- results]
          <> case hdrRes of
            Left e -> ["deferred_lighting_hdr: " <> e]
            Right _ -> []
      oks = [(n, b, pc) | (n, Right (b, pc)) <- results]
      maxPc = if null oks then 0 else maximum [pc | (_, _, pc) <- oks]
      count = length oks
      hdrReady = case hdrRes of Right _ -> True; Left _ -> False
      report =
        Phase7cShaderSuiteReport
          { p7cShadersCompiled = count
          , p7cGlslModules = [n | (n, _, _) <- oks]
          , p7cMaxPushConstantBytes = maxPc
          , p7cHdrShaderReady = hdrReady
          , p7cDiagnostics = diags
          }
      grab k = case [b | (n, b, _) <- oks, n == k] of
        (b : _) -> Right b
        [] -> Left ("missing Phase 7-C shader: " <> k)
  pure $
    if not (null diags) || count /= 8 || maxPc > 32
      then
        Left
          ( "Phase 7-C shader suite validation failed (count="
              <> T.pack (show count)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        decal <- grab "deferred_decal"
        gtao <- grab "gtao_bent_normal"
        ssr <- grab "ssr_trace"
        ssgi <- grab "ssgi_trace"
        blendC <- grab "blend_cube_map"
        convC <- grab "convolve_cube_map"
        prefC <- grab "prefilter_cube_map"
        lit <- grab "deferred_lighting"
        litHdr <- fmap fst hdrRes
        Right
          ( report
          , Phase7cCoreBinaries decal gtao ssr ssgi blendC convC prefC lit litHdr
          )
