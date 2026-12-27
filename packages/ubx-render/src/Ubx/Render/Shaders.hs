-- | Loads precompiled `{vert,frag,comp}.{spv,reflect.json}` produced by `forge_cli cook-shd`.
module Ubx.Render.Shaders
  ( loadStaticPbrShaders
  , loadGraphicsShaderPair
  , loadComputeShader
  )
where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Ubx.Core.Schema (ShaderReflectArtifact (..), validateShaderArtifact)
import Ubx.Render.Types (ShaderBinaryPair (..))

loadGraphicsPairFromDir :: Text -> Text -> FilePath -> IO (Either Text ShaderBinaryPair)
loadGraphicsPairFromDir baseName label dir = do
  let n = T.unpack baseName
      vSpv = dir </> (n <> ".vert.spv")
      vRef = dir </> (n <> ".vert.reflect.json")
      fSpv = dir </> (n <> ".frag.spv")
      fRef = dir </> (n <> ".frag.reflect.json")
  exists <- and <$> mapM doesFileExist [vSpv, vRef, fSpv, fRef]
  if not exists
    then pure (Left ("missing shader artifacts for " <> baseName <> " in " <> T.pack dir))
    else do
      vb <- BS.readFile vSpv
      vr <- BS.readFile vRef
      fb <- BS.readFile fSpv
      fr <- BS.readFile fRef
      pure $ do
        va <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact vr)
        fa <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact fr)
        validateShaderArtifact va vb
        validateShaderArtifact fa fb
        Right (ShaderBinaryPair label vb fb va.sraEntryPoint fa.sraEntryPoint)

loadComputeFromDir :: Text -> FilePath -> IO (Either Text (ByteString, Text))
loadComputeFromDir baseName dir = do
  let n = T.unpack baseName
      cSpv = dir </> (n <> ".comp.spv")
      cRef = dir </> (n <> ".comp.reflect.json")
  exists <- and <$> mapM doesFileExist [cSpv, cRef]
  if not exists
    then pure (Left ("missing compute shader " <> baseName <> " in " <> T.pack dir))
    else do
      cb <- BS.readFile cSpv
      cr <- BS.readFile cRef
      pure $ do
        ca <- either (Left . T.pack) Right (eitherDecodeStrict' @ShaderReflectArtifact cr)
        validateShaderArtifact ca cb
        Right (cb, ca.sraEntryPoint)

findFirstExisting :: [FilePath] -> IO (Maybe FilePath)
findFirstExisting [] = pure Nothing
findFirstExisting (p : ps) = do
  ok <- doesFileExist p
  if ok then pure (Just p) else findFirstExisting ps

ensureCookedSuiteDir :: Maybe FilePath -> FilePath -> IO (Either Text (Text, FilePath))
ensureCookedSuiteDir mSpirvDir projectRoot =
  case mSpirvDir of
    Just dir -> pure (Right ("precompiled_spirv", dir))
    Nothing -> do
      let cached = projectRoot </> "tmp" </> "latest" </> "cooked_shaders"
      hasStatic <- doesFileExist (cached </> "static_pbr.vert.spv")
      hasPostfx <- doesFileExist (cached </> "lookdev_postfx.comp.spv")
      if hasStatic && hasPostfx
        then pure (Right ("precompiled_spirv_cache", cached))
        else do
          mForge <-
            findFirstExisting
              [ projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/target/release/forge_cli"
              , projectRoot </> "ubuntunux_asset_manager/target/release/forge_cli"
              , "/mnt/Workspace/ubuntunux_asset_manager/target/release/forge_cli"
              ]
          mShaders <-
            findFirstExisting
              [ projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/shaders/slang/passes/static_pbr.slang"
              , projectRoot </> "ubuntunux_asset_manager/shaders/slang/passes/static_pbr.slang"
              ]
          case (mForge, mShaders) of
            (Just forgeBin, Just shaderFile) -> do
              createDirectoryIfMissing True cached
              let shadersDir =
                    if "ubuntunux-engine-hs" `T.isInfixOf` T.pack shaderFile
                      then projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/shaders"
                      else projectRoot </> "ubuntunux_asset_manager/shaders"
              (code, _out, err) <-
                readProcessWithExitCode
                  forgeBin
                  ["cook-shd", "--suite-dir", shadersDir, "--out-dir", cached]
                  ""
              case code of
                ExitSuccess -> pure (Right ("forge_cli_cooked_spirv", cached))
                ExitFailure n ->
                  pure (Left ("forge_cli cook-shd failed (" <> T.pack (show n) <> "): " <> T.pack err))
            _ -> pure (Left "could not locate forge_cli or static_pbr.slang")

loadGraphicsShaderPair :: Text -> Maybe FilePath -> FilePath -> IO (Either Text ShaderBinaryPair)
loadGraphicsShaderPair baseName mSpirvDir projectRoot = do
  eDir <- ensureCookedSuiteDir mSpirvDir projectRoot
  case eDir of
    Left err -> pure (Left err)
    Right (label, dir) -> loadGraphicsPairFromDir baseName label dir

loadComputeShader :: Text -> Maybe FilePath -> FilePath -> IO (Either Text (ByteString, Text))
loadComputeShader baseName mSpirvDir projectRoot = do
  eDir <- ensureCookedSuiteDir mSpirvDir projectRoot
  case eDir of
    Left err -> pure (Left err)
    Right (_, dir) -> loadComputeFromDir baseName dir

-- | Search `--spirv-dir` -> `tmp/latest/cooked_shaders` -> invoke `forge_cli cook-shd`.
loadStaticPbrShaders :: Maybe FilePath -> FilePath -> IO (Either Text ShaderBinaryPair)
loadStaticPbrShaders = loadGraphicsShaderPair "static_pbr"
