-- | Universal fallback-safe EN/KO localization catalog & CJK/Latin line wrapper (`Phase 9-B`).
module Ubx.Sim.Kits.L10n
  ( LocaleCode (..)
  , isCjkChar
  , wrapTextLines
  , L10nCatalog (..)
  , emptyL10nCatalog
  , defaultL10nCatalog
  , setL10nLocale
  , insertL10nEntry
  , loadL10nTableJson
  , lookupL10n
  , applyL10nToUiTree
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', withText)
import Data.ByteString (ByteString)
import Data.Char (ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Ubx.Sim.Kits.UiCore (UiNode (..), UiTree (..))

data LocaleCode = LocaleEn | LocaleKo
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance ToJSON LocaleCode where
  toJSON LocaleEn = toJSON ("en" :: Text)
  toJSON LocaleKo = toJSON ("ko" :: Text)

instance FromJSON LocaleCode where
  parseJSON = withText "LocaleCode" $ \t -> case T.toLower t of
    "en" -> pure LocaleEn
    "ko" -> pure LocaleKo
    "kr" -> pure LocaleKo
    other -> fail ("unsupported locale: " <> T.unpack other)

isCjkChar :: Char -> Bool
isCjkChar c =
  let cp = ord c
   in (cp >= 0xAC00 && cp <= 0xD7A3)
        || (cp >= 0x1100 && cp <= 0x11FF)
        || (cp >= 0x3130 && cp <= 0x318F)
        || (cp >= 0x4E00 && cp <= 0x9FFF)
        || (cp >= 0x3040 && cp <= 0x30FF)
        || (cp >= 0x3000 && cp <= 0x303F)

-- | Wraps text respecting explicit newlines, splitting CJK/Hangul char-by-char and Latin on words.
wrapTextLines :: Int -> Text -> [Text]
wrapTextLines maxCharsRaw input
  | T.null input = []
  | otherwise =
      let maxChars = max 1 maxCharsRaw
       in concatMap (wrapParagraph maxChars) (T.splitOn "\n" input)

wrapParagraph :: Int -> Text -> [Text]
wrapParagraph maxChars para
  | T.null para = [""]
  | T.any isCjkChar para = wrapCjk maxChars para
  | otherwise = wrapWords maxChars (T.words para)

wrapCjk :: Int -> Text -> [Text]
wrapCjk maxChars = go "" 0 . T.unpack
 where
  go cur _ [] = [cur | not (T.null cur)]
  go cur len (ch : rest)
    | ch == ' ' && len == 0 = go cur len rest
    | len >= maxChars =
        let next = if ch == ' ' then "" else T.singleton ch
         in cur : go next (T.length next) rest
    | otherwise = go (T.snoc cur ch) (len + 1) rest

wrapWords :: Int -> [Text] -> [Text]
wrapWords _ [] = []
wrapWords maxChars ws = go "" ws
 where
  go cur [] = [cur | not (T.null cur)]
  go cur (w : rest)
    | T.length w > maxChars =
        let chunks = T.chunksOf maxChars w
            flushed = [cur | not (T.null cur)]
         in case reverse chunks of
              (lastC : revInit) -> flushed <> reverse revInit <> go lastC rest
              [] -> flushed <> go "" rest
    | T.null cur = go w rest
    | T.length cur + 1 + T.length w <= maxChars = go (cur <> " " <> w) rest
    | otherwise = cur : go w rest

data L10nCatalog = L10nCatalog
  { l10nActive :: !LocaleCode
  , l10nFallback :: !LocaleCode
  , l10nTables :: !(Map LocaleCode (Map Text Text))
  }
  deriving stock (Eq, Show)

emptyL10nCatalog :: LocaleCode -> L10nCatalog
emptyL10nCatalog fallback = L10nCatalog fallback fallback Map.empty

defaultL10nCatalog :: L10nCatalog
defaultL10nCatalog =
  L10nCatalog
    { l10nActive = LocaleKo
    , l10nFallback = LocaleEn
    , l10nTables =
        Map.fromList
          [
            ( LocaleEn
            , Map.fromList
                [ ("ui.play", "Play")
                , ("ui.settings", "Settings")
                , ("ui.quit", "Quit")
                , ("ui.resume", "Resume")
                , ("ui.save", "Save")
                , ("ui.load", "Load")
                , ("ui.paused", "Paused")
                , ("hud.hp", "HP")
                , ("hud.stamina", "Stamina")
                , ("hud.combo", "Combo")
                ]
            )
          ,
            ( LocaleKo
            , Map.fromList
                [ ("ui.play", "게임 시작")
                , ("ui.settings", "설정")
                , ("ui.quit", "종료")
                , ("ui.resume", "계속하기")
                , ("ui.save", "저장")
                , ("ui.load", "불러오기")
                , ("ui.paused", "일시정지")
                , ("hud.hp", "체력")
                , ("hud.stamina", "스태미나")
                , ("hud.combo", "콤보")
                ]
            )
          ]
    }

setL10nLocale :: LocaleCode -> L10nCatalog -> L10nCatalog
setL10nLocale loc cat = cat {l10nActive = loc}

insertL10nEntry :: LocaleCode -> Text -> Text -> L10nCatalog -> L10nCatalog
insertL10nEntry loc k v cat =
  cat {l10nTables = Map.insertWith Map.union loc (Map.singleton k v) cat.l10nTables}

loadL10nTableJson :: LocaleCode -> ByteString -> L10nCatalog -> Either Text L10nCatalog
loadL10nTableJson loc raw cat = case eitherDecodeStrict' @(Map Text Text) raw of
  Left err -> Left (T.pack err)
  Right tbl -> Right (cat {l10nTables = Map.insertWith Map.union loc tbl cat.l10nTables})

-- | Fallback chain: active locale -> fallback locale -> key literal (never empty/crash).
lookupL10n :: L10nCatalog -> Text -> Text
lookupL10n cat key =
  case Map.lookup cat.l10nActive cat.l10nTables >>= Map.lookup key of
    Just v | not (T.null v) -> v
    _ -> case Map.lookup cat.l10nFallback cat.l10nTables >>= Map.lookup key of
      Just v | not (T.null v) -> v
      _ -> key

-- | Resolves `unLabel` via explicit `widgetId -> l10nKey` map or `"l10n:<key>"` label prefix.
applyL10nToUiTree :: L10nCatalog -> Map Text Text -> UiTree -> UiTree
applyL10nToUiTree cat idToKey tree = tree {utRoot = go tree.utRoot}
 where
  go n =
    let lbl = case Map.lookup n.unId idToKey of
          Just k -> lookupL10n cat k
          Nothing -> case T.stripPrefix "l10n:" n.unLabel of
            Just k -> lookupL10n cat k
            Nothing -> n.unLabel
     in n {unLabel = lbl, unChildren = map go n.unChildren}
