-- | Loads/cooks and reflects all 3 Phase 9-B FX Slang/GLSL stages
-- (`particle_sim.comp`, `fx_translucent.{vert,frag}`, `<= 128B` PC).
module Ubx.Render.Phase9bShaders
  ( Phase9bShaderSuiteReport (..)
  , Phase9bCoreBinaries (..)
  , loadPhase9bShaderSuite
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

data Phase9bShaderSuiteReport = Phase9bShaderSuiteReport
  { p9bShadersCompiled :: !Int
  , p9bModules :: ![Text]
  , p9bMaxPushConstantBytes :: !Int
  , p9bDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase9bShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p9bShadersCompiled
      , "modules" .= r.p9bModules
      , "max_push_constant_bytes" .= r.p9bMaxPushConstantBytes
      , "diagnostics" .= r.p9bDiagnostics
      ]

data Phase9bCoreBinaries = Phase9bCoreBinaries
  { p9bParticleSim :: !ByteString
  , p9bFxTranslucent :: !ShaderBinaryPair
  }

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
  Maybe Text ->
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (ByteString, Text, Int))
loadOne mSpirvDir root relSrc stage mEp mInc spvName = do
  eSpv <- loadOrCookShaderSource mSpirvDir root relSrc stage mEp mInc spvName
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

loadPhase9bShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase9bShaderSuiteReport, Phase9bCoreBinaries))
loadPhase9bShaderSuite mSpirvDir root = do
  eComp <-
    loadOne mSpirvDir root "glsl/fx/particle_sim.comp" "comp" Nothing Nothing "particle_sim.comp.spv"
  eVert <-
    loadOne
      mSpirvDir
      root
      "slang/passes/fx_translucent.slang"
      "vert"
      (Just "vs_main")
      (Just "slang/common")
      "fx_translucent.vert.spv"
  eFrag <-
    loadOne
      mSpirvDir
      root
      "slang/passes/fx_translucent.slang"
      "frag"
      (Just "fs_main")
      (Just "slang/common")
      "fx_translucent.frag.spv"
  let diags =
        ["particle_sim.comp: " <> e | Left e <- [eComp]]
          <> ["fx_translucent.vert: " <> e | Left e <- [eVert]]
          <> ["fx_translucent.frag: " <> e | Left e <- [eFrag]]
      pcs = [pc | Right (_, _, pc) <- [eComp, eVert, eFrag]]
      maxPc = if null pcs then 0 else maximum pcs
      count = length pcs
      mods =
        ["particle_sim" | Right _ <- [eComp]]
          <> ["fx_translucent" | Right _ <- [eVert], Right _ <- [eFrag]]
      report =
        Phase9bShaderSuiteReport
          { p9bShadersCompiled = count
          , p9bModules = mods
          , p9bMaxPushConstantBytes = maxPc
          , p9bDiagnostics = diags
          }
  pure $
    if not (null diags) || count /= 3 || maxPc > 128
      then
        Left
          ( "Phase 9-B shader suite validation failed (count="
              <> T.pack (show count)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        (compSpv, _, _) <- eComp
        (vertSpv, vEp, _) <- eVert
        (fragSpv, fEp, _) <- eFrag
        Right
          (report, Phase9bCoreBinaries compSpv (ShaderBinaryPair "fx_translucent" vertSpv fragSpv vEp fEp))
