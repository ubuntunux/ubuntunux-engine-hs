-- | Typed process bridge to shared `ubuntunux_asset_manager` tools (`ADR-013`, `ADR-014`).
module Ubx.Pipeline.ForgeBridge
  ( forgeCliPath
  , runForgeCookTex
  , runForgeCookShd
  , runForgeCookShdSource
  , runAudioAudit
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

forgeCliPath :: FilePath -> FilePath
forgeCliPath projectRoot =
  projectRoot
    </> "ubuntunux-engine-hs"
    </> "ubuntunux_asset_manager"
    </> "target"
    </> "release"
    </> "forge_cli"

runForgeCookTex :: FilePath -> FilePath -> FilePath -> Bool -> IO (Either Text Text)
runForgeCookTex projectRoot srcPng outDds srgb = do
  let bin = forgeCliPath projectRoot
  ok <- doesFileExist bin
  if not ok
    then pure (Left ("forge_cli not found: " <> T.pack bin))
    else do
      let args = ["cook-tex", "--source", srcPng, "--out-dds", outDds] <> ["--srgb" | srgb]
      (ec, out, err) <- readProcessWithExitCode bin args ""
      pure $ case ec of
        ExitSuccess -> Right (T.pack out)
        ExitFailure c -> Left ("forge_cli cook-tex failed (" <> T.pack (show c) <> "): " <> T.pack err)

runForgeCookShd :: FilePath -> FilePath -> FilePath -> IO (Either Text Text)
runForgeCookShd projectRoot suiteDir outDir = do
  let bin = forgeCliPath projectRoot
  ok <- doesFileExist bin
  if not ok
    then pure (Left ("forge_cli not found: " <> T.pack bin))
    else do
      let args = ["cook-shd", "--suite-dir", suiteDir, "--out-dir", outDir]
      (ec, out, err) <- readProcessWithExitCode bin args ""
      pure $ case ec of
        ExitSuccess -> Right (T.pack out)
        ExitFailure c -> Left ("forge_cli cook-shd failed (" <> T.pack (show c) <> "): " <> T.pack err)

runForgeCookShdSource ::
  FilePath ->
  FilePath ->
  Text ->
  Maybe Text ->
  Maybe FilePath ->
  FilePath ->
  FilePath ->
  IO (Either Text ())
runForgeCookShdSource projectRoot sourcePath stage mEntryPoint mIncludeDir outSpv outReflect = do
  let bin = forgeCliPath projectRoot
  ok <- doesFileExist bin
  if not ok
    then pure (Left ("forge_cli not found: " <> T.pack bin))
    else do
      let epArgs = maybe [] (\ep -> ["--entry-point", T.unpack ep]) mEntryPoint
          incArgs = maybe [] (\inc -> ["--include-dir", inc]) mIncludeDir
          args =
            ["cook-shd", "--source", sourcePath, "--stage", T.unpack stage]
              <> epArgs
              <> incArgs
              <> ["--out-spv", outSpv, "--out-reflect", outReflect]
      (ec, _out, err) <- readProcessWithExitCode bin args ""
      pure $ case ec of
        ExitSuccess -> Right ()
        ExitFailure c ->
          Left ("forge_cli cook-shd --source failed (" <> T.pack (show c) <> "): " <> T.pack err)

runAudioAudit :: FilePath -> IO (Either Text Text)
runAudioAudit projectRoot = do
  let script =
        projectRoot
          </> "ubuntunux-engine-hs"
          </> "ubuntunux_asset_manager"
          </> "tools"
          </> "audio"
          </> "audit_audio.py"
  (ec, out, err) <- readProcessWithExitCode "python3" [script, "--project-root", projectRoot] ""
  pure $ case ec of
    ExitSuccess -> Right (T.pack out)
    ExitFailure c -> Left ("audit_audio.py failed (" <> T.pack (show c) <> "): " <> T.pack (out <> err))
