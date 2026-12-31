-- | Compiles/loads and validates all 10+1 Phase 7-E temporal upscaling & Post-FX compute shaders
-- (10 core Phase 7-E shaders + `lookdev_postfx.comp` for the Tokusatsu 35mm film node).
module Ubx.Render.Phase7eShaders
  ( Phase7eShaderSuiteReport (..)
  , Phase7eCoreBinaries (..)
  , loadPhase7eShaderSuite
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

data Phase7eShaderSuiteReport = Phase7eShaderSuiteReport
  { p7eShadersCompiled :: !Int
  , p7eGlslModules :: ![Text]
  , p7eMaxPushConstantBytes :: !Int
  , p7eTokusatsuFilmReady :: !Bool
  , p7eDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase7eShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p7eShadersCompiled
      , "glsl_modules" .= r.p7eGlslModules
      , "max_push_constant_bytes" .= r.p7eMaxPushConstantBytes
      , "tokusatsu_film_ready" .= r.p7eTokusatsuFilmReady
      , "diagnostics" .= r.p7eDiagnostics
      ]

data Phase7eCoreBinaries = Phase7eCoreBinaries
  { p7eTaauResolve :: !ByteString
  , p7eRcasHdr :: !ByteString
  , p7eMotionBlur :: !ByteString
  , p7eBokehDof :: !ByteString
  , p7eBloomDualFilter :: !ByteString
  , p7eGodRays :: !ByteString
  , p7eAutoExposure :: !ByteString
  , p7eTonemapGrade :: !ByteString
  , p7eStylizedOutline :: !ByteString
  , p7eRetro16Bit :: !ByteString
  , p7eTokusatsuFilm :: !ByteString
  }

coreComputes :: [(Text, FilePath)]
coreComputes =
  [ ("taau_resolve", "glsl/postfx/taau_resolve.comp")
  , ("rcas_hdr", "glsl/postfx/rcas_hdr.comp")
  , ("motion_blur", "glsl/postfx/motion_blur.comp")
  , ("bokeh_dof", "glsl/postfx/bokeh_dof.comp")
  , ("bloom_dual_filter", "glsl/postfx/bloom_dual_filter.comp")
  , ("god_rays", "glsl/postfx/god_rays.comp")
  , ("auto_exposure", "glsl/postfx/auto_exposure.comp")
  , ("tonemap_grade", "glsl/postfx/tonemap_grade.comp")
  , ("stylized_outline", "glsl/postfx/stylized_outline.comp")
  , ("retro_16bit", "glsl/postfx/retro_16bit.comp")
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
  Maybe FilePath -> FilePath -> FilePath -> FilePath -> IO (Either Text (ByteString, Int))
loadOneComp mSpirvDir root relSrc spvName = do
  eSpv <- loadOrCookShaderSource mSpirvDir root relSrc "comp" Nothing Nothing spvName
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
            Right (spv, fromIntegral art.sraReflection.srPushConstantBytes)

loadPhase7eShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase7eShaderSuiteReport, Phase7eCoreBinaries))
loadPhase7eShaderSuite mSpirvDir root = do
  compRes <-
    mapM
      ( \(n, p) ->
          fmap (n,) (loadOneComp mSpirvDir root p (T.unpack n <> ".comp.spv"))
      )
      coreComputes
  filmRes <- loadOneComp mSpirvDir root "glsl/postfx/lookdev_postfx.comp" "lookdev_postfx.comp.spv"
  let compDiags = [n <> ": " <> e | (n, Left e) <- compRes]
      filmDiag = case filmRes of
        Left e -> ["lookdev_postfx: " <> e]
        Right _ -> []
      diags = compDiags <> filmDiag
      compOks = [(n, b, pc) | (n, Right (b, pc)) <- compRes]
      allPcs = [pc | (_, _, pc) <- compOks] <> [pc | Right (_, pc) <- [filmRes]]
      maxPc = if null allPcs then 0 else maximum allPcs
      count = length compOks
      filmReady = case filmRes of Right _ -> True; Left _ -> False
      report =
        Phase7eShaderSuiteReport
          { p7eShadersCompiled = count
          , p7eGlslModules = [n | (n, _, _) <- compOks]
          , p7eMaxPushConstantBytes = maxPc
          , p7eTokusatsuFilmReady = filmReady
          , p7eDiagnostics = diags
          }
      grab k = case [b | (n, b, _) <- compOks, n == k] of
        (b : _) -> Right b
        [] -> Left ("missing Phase 7-E compute shader: " <> k)
  pure $
    if not (null diags) || count /= 10 || maxPc > 48 || not filmReady
      then
        Left
          ( "Phase 7-E shader suite validation failed (count="
              <> T.pack (show count)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        taau <- grab "taau_resolve"
        rcas <- grab "rcas_hdr"
        mblur <- grab "motion_blur"
        dof <- grab "bokeh_dof"
        bloom <- grab "bloom_dual_filter"
        god <- grab "god_rays"
        aexp <- grab "auto_exposure"
        tone <- grab "tonemap_grade"
        outl <- grab "stylized_outline"
        retro <- grab "retro_16bit"
        (film, _) <- filmRes
        Right
          ( report
          , Phase7eCoreBinaries taau rcas mblur dof bloom god aexp tone outl retro film
          )
