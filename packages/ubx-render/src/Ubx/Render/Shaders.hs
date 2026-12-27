-- | Loads precompiled `static_pbr.{vert,frag}.{spv,reflect.json}` produced by `forge_cli cook-shd`.
module Ubx.Render.Shaders
  ( loadStaticPbrShaders
  )
where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Ubx.Core.Schema (ShaderReflectArtifact (..), validateShaderArtifact)
import Ubx.Render.Types (ShaderBinaryPair (..))

loadPairFromDir :: Text -> FilePath -> IO (Either Text ShaderBinaryPair)
loadPairFromDir label dir = do
  let vSpv = dir </> "static_pbr.vert.spv"
      vRef = dir </> "static_pbr.vert.reflect.json"
      fSpv = dir </> "static_pbr.frag.spv"
      fRef = dir </> "static_pbr.frag.reflect.json"
  exists <- and <$> mapM doesFileExist [vSpv, vRef, fSpv, fRef]
  if not exists
    then pure (Left ("missing shader artifacts in " <> T.pack dir))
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

findFirstExisting :: [FilePath] -> IO (Maybe FilePath)
findFirstExisting [] = pure Nothing
findFirstExisting (p : ps) = do
  ok <- doesFileExist p
  if ok then pure (Just p) else findFirstExisting ps

-- | Search `--spirv-dir` -> `tmp/latest/cooked_shaders` -> invoke `forge_cli cook-shd`.
loadStaticPbrShaders :: Maybe FilePath -> FilePath -> IO (Either Text ShaderBinaryPair)
loadStaticPbrShaders mSpirvDir projectRoot = do
  case mSpirvDir of
    Just dir -> loadPairFromDir "precompiled_spirv" dir
    Nothing -> do
      let cached = projectRoot </> "tmp" </> "latest" </> "cooked_shaders"
      res <- loadPairFromDir "precompiled_spirv_cache" cached
      case res of
        Right pair -> pure (Right pair)
        Left _ -> do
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
                ExitSuccess -> loadPairFromDir "forge_cli_cooked_spirv" cached
                ExitFailure n ->
                  pure (Left ("forge_cli cook-shd failed (" <> T.pack (show n) <> "): " <> T.pack err))
            _ -> pure (Left "could not locate forge_cli or static_pbr.slang")
