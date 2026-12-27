{-# LANGUAGE LambdaCase #-}

-- | Copy-free `asset_layer.json` DFS overlay stack loader and strict checker (`ADR-012`).
module Ubx.Runtime.LayerVfs
  ( LoadedLayer (..)
  , LayerOverrideReport (..)
  , LayerStackSummary (..)
  , loadLayerStack
  , openProjectVfs
  , inspectLayerStack
  )
where

import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict')
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import Ubx.Core.Ids (normalizeLogicalPath)
import Ubx.Core.Schema

data LoadedLayer = LoadedLayer
  { llManifest :: !AssetLayerManifest
  , llRoot :: !FilePath
  }
  deriving stock (Eq, Show)

data LayerOverrideReport = LayerOverrideReport
  { lorLogicalPath :: !Text
  , lorWinnerLayer :: !Text
  , lorShadowedLayers :: ![Text]
  , lorAllowed :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LayerOverrideReport
instance FromJSON LayerOverrideReport

data LayerStackSummary = LayerStackSummary
  { lssProjectRoot :: !Text
  , lssLayerIds :: ![Text]
  , lssEntryCount :: !Int
  , lssLayerEntryCounts :: !(Map Text Int)
  , lssOverrides :: ![LayerOverrideReport]
  , lssUnexpectedOverrideCount :: !Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LayerStackSummary
instance FromJSON LayerStackSummary

loadLayerStack :: FilePath -> IO (Either Text [LoadedLayer])
loadLayerStack rootDir = do
  absRoot <- canonicalizePath rootDir
  go Set.empty Set.empty 0 absRoot
 where
  go :: Set FilePath -> Set Text -> Int -> FilePath -> IO (Either Text [LoadedLayer])
  go visiting seenIds depth dir
    | depth > 8 = pure (Left "asset_layer parent depth exceeds maximum of 8")
    | Set.member dir visiting = pure (Left ("cyclic asset_layer dependency at " <> T.pack dir))
    | otherwise = do
        let mPath = dir </> "asset_layer.json"
        exists <- doesFileExist mPath
        if not exists
          then pure (Left ("missing asset_layer.json at " <> T.pack mPath))
          else do
            raw <- BS.readFile mPath
            case eitherDecodeStrict' @AssetLayerManifest raw of
              Left err -> pure (Left ("invalid asset_layer.json: " <> T.pack err))
              Right mf ->
                case validateLayerManifest mf of
                  Left err -> pure (Left err)
                  Right ()
                    | Set.member mf.almLayerId seenIds ->
                        pure (Left ("duplicate layer_id: " <> mf.almLayerId))
                    | otherwise -> do
                        let visiting' = Set.insert dir visiting
                            seenIds' = Set.insert mf.almLayerId seenIds
                            self = LoadedLayer mf dir
                        loadParents mf.almKind visiting' seenIds' (depth + 1) dir mf.almParents [self]

  loadParents _ _ _ _ _ [] acc = pure (Right acc)
  loadParents childKind visiting seenIds depth dir (pRel : rest) acc = do
    pAbs <- canonicalizePath (dir </> T.unpack pRel)
    eSub <- go visiting seenIds depth pAbs
    case eSub of
      Left err -> pure (Left err)
      Right sub ->
        if childKind == LayerEngine && any (\l -> l.llManifest.almKind == LayerGame) sub
          then pure (Left "engine layer must not inherit from a game layer")
          else
            let seenIds' = foldl' (\s l -> Set.insert l.llManifest.almLayerId s) seenIds sub
             in loadParents childKind visiting seenIds' depth dir rest (acc <> sub)

resolveInLayer :: LoadedLayer -> Text -> IO (Maybe FilePath)
resolveInLayer layer logicalPath = do
  let norm = normalizeLogicalPath logicalPath
      prefix = T.takeWhile (/= '/') norm
      rest = T.drop 1 (T.dropWhile (/= '/') norm)
      matches = [m | m <- layer.llManifest.almMounts, m.amPrefix == prefix]
  case matches of
    [] -> pure Nothing
    (m : _) -> do
      let candidate = layer.llRoot </> T.unpack m.amDir </> T.unpack rest
      exists <- doesFileExist candidate
      pure (if exists then Just candidate else Nothing)

openProjectVfs :: FilePath -> IO (Either Text (VirtualAssetIo, [LoadedLayer]))
openProjectVfs rootDir = do
  eStack <- loadLayerStack rootDir
  case eStack of
    Left err -> pure (Left err)
    Right stack -> do
      let readBytes p =
            findFirst p stack >>= \case
              Just fp -> Right <$> BS.readFile fp
              Nothing -> pure (Left ("asset not found in layer stack: " <> p))
          exists p = isJust <$> findFirst p stack
          listFiles prefix = do
            allLists <- mapM (`listLayerPrefix` prefix) stack
            pure (sort (Set.toList (Set.fromList (concat allLists))))
      pure (Right (VirtualAssetIo readBytes exists listFiles, stack))
 where
  findFirst _ [] = pure Nothing
  findFirst p (l : ls) = do
    m <- resolveInLayer l p
    case m of
      Just fp -> pure (Just fp)
      Nothing -> findFirst p ls

listLayerPrefix :: LoadedLayer -> Text -> IO [Text]
listLayerPrefix layer prefix = do
  let norm = normalizeLogicalPath prefix
      pHead = T.takeWhile (/= '/') norm
      matching = [m | m <- layer.llManifest.almMounts, T.null norm || m.amPrefix == pHead]
  lists <- mapM (\m -> walkMount (layer.llRoot </> T.unpack m.amDir) m.amPrefix) matching
  pure [p | p <- concat lists, T.null norm || norm `T.isPrefixOf` p]

walkMount :: FilePath -> Text -> IO [Text]
walkMount dir logicalBase = do
  ok <- doesDirectoryExist dir
  if not ok
    then pure []
    else do
      names <- sort <$> listDirectory dir
      concat
        <$> mapM
          ( \name -> do
              let full = dir </> name
                  logPath = logicalBase <> "/" <> T.pack name
              isDir <- doesDirectoryExist full
              if isDir then walkMount full logPath else pure [logPath]
          )
          names

inspectLayerStack :: FilePath -> IO (Either Text LayerStackSummary)
inspectLayerStack rootDir = do
  eStack <- loadLayerStack rootDir
  case eStack of
    Left err -> pure (Left err)
    Right stack -> do
      perLayer <-
        mapM
          ( \l -> do
              files <- listLayerPrefix l "assets"
              pure (l, files)
          )
          stack
      let winnersAndShadows =
            foldl'
              ( \acc (l, files) ->
                  foldl'
                    ( \m f ->
                        Map.insertWith (flip (<>)) f [(l.llManifest.almLayerId, l.llManifest.almAllowedOverrides)] m
                    )
                    acc
                    files
              )
              (Map.empty :: Map Text [(Text, [Text])])
              perLayer
          overrides =
            [ LayerOverrideReport
                lp
                winId
                (map fst rest)
                (normalizeLogicalPath lp `elem` map normalizeLogicalPath winAllowed)
            | (lp, (winId, winAllowed) : rest) <- Map.toAscList winnersAndShadows
            , not (null rest)
            ]
          counts =
            Map.fromList
              [ (l.llManifest.almLayerId, length files)
              | (l, files) <- perLayer
              ]
          unexp = length [o | o <- overrides, not o.lorAllowed]
      pure $
        Right
          LayerStackSummary
            { lssProjectRoot = T.pack rootDir
            , lssLayerIds = map (.llManifest.almLayerId) stack
            , lssEntryCount = Map.size winnersAndShadows
            , lssLayerEntryCounts = counts
            , lssOverrides = overrides
            , lssUnexpectedOverrideCount = unexp
            }
