-- | Compiles/loads and validates all 11+1 Phase 7-D environment & translucent shaders
-- (7 GLSL compute + 2 Slang vert/frag pairs + `atmo_deferred_composite.comp` ready for Phase 10-B).
module Ubx.Render.Phase7dShaders
  ( Phase7dShaderSuiteReport (..)
  , Phase7dCoreBinaries (..)
  , loadPhase7dShaderSuite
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

data Phase7dShaderSuiteReport = Phase7dShaderSuiteReport
  { p7dShadersCompiled :: !Int
  , p7dGlslModules :: ![Text]
  , p7dSlangModules :: ![Text]
  , p7dMaxPushConstantBytes :: !Int
  , p7dDeferredAtmoReady :: !Bool
  , p7dDiagnostics :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Phase7dShaderSuiteReport where
  toJSON r =
    object
      [ "shaders_compiled" .= r.p7dShadersCompiled
      , "glsl_modules" .= r.p7dGlslModules
      , "slang_modules" .= r.p7dSlangModules
      , "max_push_constant_bytes" .= r.p7dMaxPushConstantBytes
      , "deferred_atmo_ready" .= r.p7dDeferredAtmoReady
      , "diagnostics" .= r.p7dDiagnostics
      ]

data Phase7dCoreBinaries = Phase7dCoreBinaries
  { p7dAtmoTransmittance :: !ByteString
  , p7dAtmoIrradiance :: !ByteString
  , p7dAtmoScattering :: !ByteString
  , p7dAtmoSkyComposite :: !ByteString
  , p7dAtmoDeferredComposite :: !ByteString
  , p7dFroxelInject :: !ByteString
  , p7dFroxelIntegrate :: !ByteString
  , p7dFftOceanSpectrum :: !ByteString
  , p7dWater :: !ShaderBinaryPair
  , p7dStylizedFx :: !ShaderBinaryPair
  }

coreComputes :: [(Text, FilePath)]
coreComputes =
  [ ("atmo_transmittance", "glsl/atmosphere/atmo_transmittance.comp")
  , ("atmo_irradiance", "glsl/atmosphere/atmo_irradiance.comp")
  , ("atmo_scattering", "glsl/atmosphere/atmo_scattering.comp")
  , ("atmo_sky_composite", "glsl/atmosphere/atmo_sky_composite.comp")
  , ("froxel_inject", "glsl/volumetrics/froxel_inject.comp")
  , ("froxel_integrate", "glsl/volumetrics/froxel_integrate.comp")
  , ("fft_ocean_spectrum", "glsl/ocean/fft_ocean_spectrum.comp")
  ]

slangPairs :: [(Text, FilePath)]
slangPairs =
  [ ("water_surface", "slang/passes/water_surface.slang")
  , ("forward_stylized_fx", "slang/passes/forward_stylized_fx.slang")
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

loadPhase7dShaderSuite ::
  Maybe FilePath ->
  FilePath ->
  IO (Either Text (Phase7dShaderSuiteReport, Phase7dCoreBinaries))
loadPhase7dShaderSuite mSpirvDir root = do
  compRes <-
    mapM
      ( \(n, p) ->
          fmap (n,) (loadOne mSpirvDir root p "comp" Nothing Nothing (T.unpack n <> ".comp.spv"))
      )
      coreComputes
  defAtmoRes <-
    loadOne
      mSpirvDir
      root
      "glsl/atmosphere/atmo_deferred_composite.comp"
      "comp"
      Nothing
      Nothing
      "atmo_deferred_composite.comp.spv"
  pairRes <-
    mapM
      ( \(n, p) -> do
          ev <-
            loadOne mSpirvDir root p "vert" (Just "vs_main") (Just "slang/common") (T.unpack n <> ".vert.spv")
          ef <-
            loadOne mSpirvDir root p "frag" (Just "fs_main") (Just "slang/common") (T.unpack n <> ".frag.spv")
          pure (n, ev, ef)
      )
      slangPairs
  let compDiags = [n <> ": " <> e | (n, Left e) <- compRes]
      pairDiags =
        concat
          [ [n <> ".vert: " <> e | Left e <- [ev]] <> [n <> ".frag: " <> e | Left e <- [ef]]
          | (n, ev, ef) <- pairRes
          ]
      defDiag = case defAtmoRes of
        Left e -> ["atmo_deferred_composite: " <> e]
        Right _ -> []
      diags = compDiags <> pairDiags <> defDiag
      compOks = [(n, b, pc) | (n, Right (b, _, pc)) <- compRes]
      pairOks =
        [ (n, ShaderBinaryPair n vb fb vEp fEp, max vpc fpc)
        | (n, Right (vb, vEp, vpc), Right (fb, fEp, fpc)) <- pairRes
        ]
      allPcs = [pc | (_, _, pc) <- compOks] <> [pc | (_, _, pc) <- pairOks]
      maxPc = if null allPcs then 0 else maximum allPcs
      count = length compOks + 2 * length pairOks
      defReady = case defAtmoRes of Right _ -> True; Left _ -> False
      report =
        Phase7dShaderSuiteReport
          { p7dShadersCompiled = count
          , p7dGlslModules = [n | (n, _, _) <- compOks]
          , p7dSlangModules = [n | (n, _, _) <- pairOks]
          , p7dMaxPushConstantBytes = maxPc
          , p7dDeferredAtmoReady = defReady
          , p7dDiagnostics = diags
          }
      grabComp k = case [b | (n, b, _) <- compOks, n == k] of
        (b : _) -> Right b
        [] -> Left ("missing Phase 7-D compute shader: " <> k)
      grabPair k = case [p | (n, p, _) <- pairOks, n == k] of
        (p : _) -> Right p
        [] -> Left ("missing Phase 7-D slang pair: " <> k)
  pure $
    if not (null diags) || count /= 11 || maxPc > 64 || not defReady
      then
        Left
          ( "Phase 7-D shader suite validation failed (count="
              <> T.pack (show count)
              <> ", max_pc="
              <> T.pack (show maxPc)
              <> "): "
              <> T.intercalate "; " diags
          )
      else do
        trans <- grabComp "atmo_transmittance"
        irr <- grabComp "atmo_irradiance"
        scat <- grabComp "atmo_scattering"
        skyC <- grabComp "atmo_sky_composite"
        fInj <- grabComp "froxel_inject"
        fInt <- grabComp "froxel_integrate"
        ocean <- grabComp "fft_ocean_spectrum"
        water <- grabPair "water_surface"
        fx <- grabPair "forward_stylized_fx"
        (defAtmo, _, _) <- defAtmoRes
        Right
          ( report
          , Phase7dCoreBinaries trans irr scat skyC defAtmo fInj fInt ocean water fx
          )
