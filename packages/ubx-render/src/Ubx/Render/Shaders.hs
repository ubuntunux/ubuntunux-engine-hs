-- | Loads precompiled `{vert,frag,comp}.{spv,reflect.json}` produced by `forge_cli cook-shd`.
module Ubx.Render.Shaders
  ( loadStaticPbrShaders
  , loadGraphicsShaderPair
  , loadComputeShader
  , loadOrCookShaderSource
  , resolveShaderReflectPath
  , loadAovInspectorShader
  )
where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath (replaceExtension, (</>))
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
      let bundled = projectRoot </> "shaders" </> "spirv"
      hasBundled <- doesFileExist (bundled </> "static_pbr.vert.spv")
      if hasBundled
        then pure (Right ("precompiled_spirv", bundled))
        else do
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
    Right (label, dir) -> do
      res <- loadGraphicsPairFromDir baseName label dir
      case res of
        Right pair -> pure (Right pair)
        Left _ -> do
          subRes <- loadGraphicsPairFromDir baseName label (dir </> "full_gfx")
          pure (either (const res) Right subRes)

loadComputeShader :: Text -> Maybe FilePath -> FilePath -> IO (Either Text (ByteString, Text))
loadComputeShader baseName mSpirvDir projectRoot = do
  eDir <- ensureCookedSuiteDir mSpirvDir projectRoot
  case eDir of
    Left err -> pure (Left err)
    Right (_, dir) -> do
      res <- loadComputeFromDir baseName dir
      case res of
        Right comp -> pure (Right comp)
        Left _ -> do
          subRes <- loadComputeFromDir baseName (dir </> "full_gfx")
          pure (either (const res) Right subRes)

-- | Search `--spirv-dir` -> `tmp/latest/cooked_shaders` -> invoke `forge_cli cook-shd`.
loadStaticPbrShaders :: Maybe FilePath -> FilePath -> IO (Either Text ShaderBinaryPair)
loadStaticPbrShaders = loadGraphicsShaderPair "static_pbr"

-- | Resolve a `.reflect.json` sidecar checking explicit `--spirv-dir`, bundled
-- `shaders/spirv` (`full_gfx`), and `tmp/latest/cooked_shaders`.
resolveShaderReflectPath :: Maybe FilePath -> FilePath -> FilePath -> IO (Maybe FilePath)
resolveShaderReflectPath mSpirvDir projectRoot spvName =
  let refName = replaceExtension spvName ".reflect.json"
      cands =
        maybe [] (\d -> [d </> refName, d </> "full_gfx" </> refName]) mSpirvDir
          <> [ projectRoot </> "shaders" </> "spirv" </> refName
             , projectRoot </> "shaders" </> "spirv" </> "full_gfx" </> refName
             , projectRoot </> "tmp" </> "latest" </> "cooked_shaders" </> refName
             ]
   in findFirstExisting cands

-- | Load a single shader `.spv` from `mSpirvDir`, bundled `shaders/spirv` (`full_gfx`),
-- or `tmp/latest/cooked_shaders`, invoking `forge_cli cook-shd --source` on demand if missing or stale.
loadOrCookShaderSource ::
  Maybe FilePath ->
  FilePath ->
  FilePath ->
  Text ->
  Maybe Text ->
  Maybe FilePath ->
  FilePath ->
  IO (Either Text ByteString)
loadOrCookShaderSource mSpirvDir projectRoot relShaderPath stage mEntryPoint mIncludeRel spvFileName = do
  let precompiledCands =
        maybe [] (\dir -> [dir </> spvFileName, dir </> "full_gfx" </> spvFileName]) mSpirvDir
          <> [ projectRoot </> "shaders" </> "spirv" </> spvFileName
             , projectRoot </> "shaders" </> "spirv" </> "full_gfx" </> spvFileName
             ]
  mPrecompiled <- findFirstExisting precompiledCands
  case mPrecompiled of
    Just p -> Right <$> BS.readFile p
    Nothing -> do
      mSource <-
        findFirstExisting
          [ projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/shaders" </> relShaderPath
          , projectRoot </> "ubuntunux_asset_manager/shaders" </> relShaderPath
          ]
      let cachedDir = projectRoot </> "tmp" </> "latest" </> "cooked_shaders"
          cachedSpv = cachedDir </> spvFileName
          cachedRef = cachedDir </> replaceExtension spvFileName ".reflect.json"
      hasCached <- doesFileExist cachedSpv
      isFresh <- case (hasCached, mSource) of
        (True, Just src) -> do
          tCache <- getModificationTime cachedSpv
          tSrc <- getModificationTime src
          pure (tCache >= tSrc)
        (True, Nothing) -> pure True
        _ -> pure False
      if isFresh
        then Right <$> BS.readFile cachedSpv
        else case mSource of
          Nothing -> pure (Left ("could not locate shader source: " <> T.pack relShaderPath))
          Just srcPath -> do
            mForge <-
              findFirstExisting
                [ projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/target/release/forge_cli"
                , projectRoot </> "ubuntunux_asset_manager/target/release/forge_cli"
                , "/mnt/Workspace/ubuntunux_asset_manager/target/release/forge_cli"
                ]
            case mForge of
              Nothing -> pure (Left "could not locate forge_cli binary")
              Just forgeBin -> do
                createDirectoryIfMissing True cachedDir
                let shadersRoot =
                      if "ubuntunux-engine-hs" `T.isInfixOf` T.pack srcPath
                        then projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/shaders"
                        else projectRoot </> "ubuntunux_asset_manager/shaders"
                    epArgs = maybe [] (\ep -> ["--entry-point", T.unpack ep]) mEntryPoint
                    incArgs = maybe [] (\inc -> ["--include-dir", shadersRoot </> inc]) mIncludeRel
                    args =
                      ["cook-shd", "--source", srcPath, "--stage", T.unpack stage]
                        <> epArgs
                        <> incArgs
                        <> ["--out-spv", cachedSpv, "--out-reflect", cachedRef]
                (code, _out, err) <- readProcessWithExitCode forgeBin args ""
                case code of
                  ExitSuccess -> Right <$> BS.readFile cachedSpv
                  ExitFailure n ->
                    pure
                      ( Left
                          ( "forge_cli cook-shd --source failed ("
                              <> T.pack (show n)
                              <> "): "
                              <> T.pack err
                          )
                      )

-- | Load or cook `shaders/glsl/postfx/aov_inspector.comp` (`Phase 7-A`).
loadAovInspectorShader :: Maybe FilePath -> FilePath -> IO (Either Text ByteString)
loadAovInspectorShader mSpirvDir projectRoot =
  loadOrCookShaderSource
    mSpirvDir
    projectRoot
    "glsl/postfx/aov_inspector.comp"
    "comp"
    Nothing
    Nothing
    "aov_inspector.comp.spv"
