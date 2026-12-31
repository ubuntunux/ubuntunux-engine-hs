{-# LANGUAGE CPP #-}
#ifdef UBX_FREETYPE_FONT
{-# LANGUAGE ForeignFunctionInterface #-}
#endif

-- | Korean TTF/TTC 4x-supersampled font atlas & broadcast UI overlay compositor (`Phase 5`).
module Ubx.Render.Font
  ( GlyphBitmap (..)
  , FontAtlas (..)
  , ExtractedFontMeta (..)
  , stoneagePerceptualAlphaLut
  , defaultKoreanFontPath
  , buildTextFontAtlas
  , rasterizeKoreanTextAtlas
  , compositeUiOverlayRgba
  )
where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Char (ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector.Storable qualified as VS
import Data.Word (Word8)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
#ifdef UBX_FREETYPE_FONT
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Word (Word32)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)

foreign import ccall safe "ubx_ft_rasterize_glyph_4x"
  c_ftRasterize4x ::
    Ptr Word8 ->
    CInt ->
    CInt ->
    CUInt ->
    CInt ->
    CInt ->
    CInt ->
    Ptr Word8 ->
    Ptr CInt ->
    Ptr CInt ->
    Ptr CInt ->
    Ptr CInt ->
    Ptr CInt ->
    IO CInt
#endif

data GlyphBitmap = GlyphBitmap
  { gbChar :: !Char
  , gbWidth :: !Int
  , gbHeight :: !Int
  , gbBearingX :: !Int
  , gbBearingY :: !Int
  , gbAdvance :: !Int
  , gbAlpha :: !(VS.Vector Word8)
  }
  deriving stock (Eq, Show)

data FontAtlas = FontAtlas
  { faFontSource :: !Text
  , faPixelHeight :: !Int
  , faSupersample :: !Int
  , faBackend :: !Text
  , faGlyphs :: !(Map Char GlyphBitmap)
  }
  deriving stock (Eq, Show)

-- | Metadata schema emitted by shared `tools/font/extract_font.py` (`.fontmeta.json`).
data ExtractedFontMeta = ExtractedFontMeta
  { efmFontName :: !Text
  , efmAtlasWidth :: !Int
  , efmAtlasHeight :: !Int
  , efmPixelHeight :: !Int
  , efmGlyphCount :: !Int
  }
  deriving stock (Eq, Show)

instance FromJSON ExtractedFontMeta where
  parseJSON = withObject "ExtractedFontMeta" $ \o ->
    ExtractedFontMeta
      <$> o .:? "font_name" .!= "extracted"
      <*> o .: "atlas_width"
      <*> o .: "atlas_height"
      <*> o .: "pixel_height"
      <*> o .:? "glyph_count" .!= 0

-- | StoneAge perceptual alpha ramp (`gamma=0.90`, `contrast=0.45`) for `R8_UNORM` atlases.
stoneagePerceptualAlphaLut :: Float -> Float -> VS.Vector Word8
stoneagePerceptualAlphaLut gamma contrast =
  VS.generate 256 $ \i ->
    let a = fromIntegral i / 255.0 :: Float
        g = a ** gamma
        c = max 0.0 (min 1.0 ((g - 0.5) * (1.0 + contrast) + 0.5))
     in round (c * 255.0)

defaultKoreanFontPath :: FilePath
defaultKoreanFontPath = "/usr/share/fonts/opentype/noto/NotoSansCJK-Medium.ttc"

-- | Resolve the first existing Korean font path across explicit path, `UBX_FONT_PATH`,
-- bundled project paths, and OS fallbacks (Linux/Windows/macOS).
resolveKoreanFontPath :: FilePath -> IO (Maybe FilePath)
resolveKoreanFontPath explicitPath = do
  mEnv <- lookupEnv "UBX_FONT_PATH"
  let candidates =
        [explicitPath | not (null explicitPath)]
          <> [p | Just p <- [mEnv], not (null p)]
          <> [ "assets/fonts/Pretendard-Regular.ttf"
             , "ubuntunux-engine-hs/assets/fonts/Pretendard-Regular.ttf"
             , "assets/fonts/D2Coding-Regular.ttf"
             , "ubuntunux-engine-hs/assets/fonts/D2Coding-Regular.ttf"
             , "assets/fonts/engine/NotoSansKR-Medium.ttf"
             , "ubuntunux-engine-hs/assets/fonts/engine/NotoSansKR-Medium.ttf"
             , "/usr/share/fonts/opentype/noto/NotoSansCJK-Medium.ttc"
             , "/usr/share/fonts/truetype/noto/NotoSansKR-Regular.ttf"
             , "/usr/share/fonts/truetype/nanum/NanumGothic.ttf"
             , "C:/Windows/Fonts/malgun.ttf"
             , "C:/Windows/Fonts/malgunbd.ttf"
             , "/System/Library/Fonts/AppleSDGothicNeo.ttc"
             ]
      pickFirst [] = pure Nothing
      pickFirst (p : ps) = do
        ok <- doesFileExist p
        if ok then pure (Just p) else pickFirst ps
  pickFirst candidates

-- | Builds a glyph atlas covering every distinct character in the given text list.
buildTextFontAtlas :: Int -> [Text] -> IO FontAtlas
buildTextFontAtlas = rasterizeKoreanTextAtlas defaultKoreanFontPath

rasterizeKoreanTextAtlas :: FilePath -> Int -> [Text] -> IO FontAtlas
rasterizeKoreanTextAtlas fontPath pxH linesTxt = do
  let uniqChars = Map.keys (Map.fromList [(c, ()) | t <- linesTxt, c <- T.unpack t])
  mResolved <- resolveKoreanFontPath fontPath
#ifdef UBX_FREETYPE_FONT
  case mResolved of
    Just resolved -> do
      fontBytes <- BS.readFile resolved
      pairs <- mapM (rasterizeOneFt fontBytes pxH) uniqChars
      pure (FontAtlas (T.pack resolved) pxH 4 "freetype2_memory_4x_scurve" (Map.fromList pairs))
    Nothing -> pure (fallbackAtlas fontPath pxH uniqChars)
#else
  let _ = mResolved
  pure (fallbackAtlas fontPath pxH uniqChars)
#endif

#ifdef UBX_FREETYPE_FONT
rasterizeOneFt :: ByteString -> Int -> Char -> IO (Char, GlyphBitmap)
rasterizeOneFt fontBytes pxH ch
  | ch == ' ' =
      pure (ch, GlyphBitmap ch 0 0 0 0 (max 4 (pxH `div` 3)) VS.empty)
  | otherwise = do
      let maxW = max 16 (pxH * 2)
          maxH = max 16 (pxH * 2)
          cp = fromIntegral (ord ch) :: Word32
      unsafeUseAsCStringLen fontBytes $ \(ptr, len) ->
        allocaArray (maxW * maxH) $ \outBuf ->
          alloca $ \pW ->
            alloca $ \pH ->
              alloca $ \pBx ->
                alloca $ \pBy ->
                  alloca $ \pAdv -> do
                    rc <-
                      c_ftRasterize4x
                        (castPtr ptr)
                        (fromIntegral len)
                        0
                        (fromIntegral cp)
                        (fromIntegral pxH)
                        (fromIntegral maxW)
                        (fromIntegral maxH)
                        outBuf
                        pW
                        pH
                        pBx
                        pBy
                        pAdv
                    if rc /= 0
                      then pure (ch, fallbackGlyph pxH ch)
                      else do
                        gw <- fromIntegral <$> peek pW
                        gh <- fromIntegral <$> peek pH
                        bx <- fromIntegral <$> peek pBx
                        by <- fromIntegral <$> peek pBy
                        adv <- fromIntegral <$> peek pAdv
                        raw <- peekArray (maxW * maxH) outBuf
                        let packed =
                              VS.generate (max 0 (gw * gh)) $ \i ->
                                let y = i `div` max 1 gw
                                    x = i `mod` max 1 gw
                                 in raw !! (y * maxW + x)
                        pure (ch, GlyphBitmap ch gw gh bx by (max 1 adv) packed)
#endif

fallbackAtlas :: FilePath -> Int -> [Char] -> FontAtlas
fallbackAtlas fontPath pxH chars =
  FontAtlas
    (T.pack fontPath)
    pxH
    1
    "fallback_block"
    (Map.fromList [(c, fallbackGlyph pxH c) | c <- chars])

fallbackGlyph :: Int -> Char -> GlyphBitmap
fallbackGlyph pxH ch
  | ch == ' ' = GlyphBitmap ch 0 0 0 0 (max 4 (pxH `div` 3)) VS.empty
  | otherwise =
      let w = max 4 (pxH `div` 2)
          h = max 6 ((pxH * 3) `div` 4)
       in GlyphBitmap ch w h 0 h (w + 2) (VS.replicate (w * h) 210)

-- | Composites a 1970s CRT TV wood bezel, translucent rounded HUD bars, gauge fills,
-- and rasterized Korean text glyphs directly onto an RGBA8 framebuffer.
compositeUiOverlayRgba ::
  Int ->
  Int ->
  FontAtlas ->
  Text ->
  Text ->
  Text ->
  Text ->
  Float ->
  Float ->
  Float ->
  VS.Vector Word8 ->
  VS.Vector Word8
compositeUiOverlayRgba w h atlas titleTxt hudTxt cityTxt ratingTxt hpPct dinoPct combinePct base =
  let
    -- Draw text alpha map once for fast pure lookup during pixel generation.
    textPlacements =
      [ (26, 22, titleTxt, (255, 226, 128))
      , (26, h - 54, hudTxt, (240, 248, 255))
      , (26, h - 30, cityTxt, (140, 232, 255))
      , (w - 190, 22, ratingTxt, (255, 198, 92))
      ]
    textAlphaMap :: Map (Int, Int) (Word8, (Word8, Word8, Word8))
    textAlphaMap = foldl placeLine Map.empty textPlacements
    placeLine acc (sx, baselineY, txt, col) =
      fst $
        foldl
          ( \(m, curX) ch ->
              case Map.lookup ch atlas.faGlyphs of
                Nothing -> (m, curX + max 5 (atlas.faPixelHeight `div` 3))
                Just g ->
                  let x0 = curX + g.gbBearingX
                      y0 = baselineY - g.gbBearingY + atlas.faPixelHeight
                      m' =
                        foldl
                          ( \mm idx ->
                              let gx = idx `mod` max 1 g.gbWidth
                                  gy = idx `div` max 1 g.gbWidth
                                  a = g.gbAlpha VS.! idx
                                  px = x0 + gx
                                  py = y0 + gy
                               in if a > 12 && px >= 0 && px < w && py >= 0 && py < h
                                    then Map.insertWith keepBrighter (px, py) (a, col) mm
                                    else mm
                          )
                          m
                          [0 .. VS.length g.gbAlpha - 1]
                   in (m', curX + g.gbAdvance)
          )
          (acc, sx)
          (T.unpack txt)
    keepBrighter new@(a1, _) old@(a2, _) = if a1 >= a2 then new else old
    blend :: Word8 -> Word8 -> Word8 -> Word8
    blend cBg cFg a =
      let af = fromIntegral a / 255.0 :: Float
       in round (max 0.0 (min 255.0 (fromIntegral cBg * (1.0 - af) + fromIntegral cFg * af)))
    gaugeAt ::
      Int ->
      Int ->
      Int ->
      Float ->
      (Word8, Word8, Word8) ->
      Maybe (Word8, Word8, Word8, Word8)
    gaugeAt px py y0 fillPct (gr, gg, gb) =
      let gx0 = w - 210
          gw = 180
          gh = 9
       in if px >= gx0 && px < gx0 + gw && py >= y0 && py < y0 + gh
            then
              let filled = round (fromIntegral gw * max 0.0 (min 1.0 (fillPct / 100.0))) :: Int
               in if px < gx0 + filled then Just (gr, gg, gb, 235) else Just (22, 26, 36, 200)
            else Nothing
   in
    VS.generate (w * h * 4) $ \i ->
      let pIdx = i `div` 4
          ch = i `mod` 4
          px = pIdx `mod` w
          py = pIdx `div` w
          bgR = base VS.! (pIdx * 4)
          bgG = base VS.! (pIdx * 4 + 1)
          bgB = base VS.! (pIdx * 4 + 2)
          -- Subtle CRT scanline dimming
          scan = if even py then 1.0 :: Float else 0.91
          sR = round (fromIntegral bgR * scan) :: Word8
          sG = round (fromIntegral bgG * scan) :: Word8
          sB = round (fromIntegral bgB * scan) :: Word8
          -- CRT wood frame border (10px)
          isBezel = px < 10 || px >= w - 10 || py < 10 || py >= h - 10
          isInnerTrim = not isBezel && (px < 12 || px >= w - 12 || py < 12 || py >= h - 12)
          -- Top & bottom translucent broadcast bars
          inTopBar = px >= 16 && px < w - 16 && py >= 16 && py < 48
          inBotBar = px >= 16 && px < w - 16 && py >= h - 62 && py < h - 14
          gCol =
            case gaugeAt px py (h - 54) hpPct (72, 224, 128) of
              Just c -> Just c
              Nothing ->
                case gaugeAt px py (h - 40) dinoPct (245, 198, 62) of
                  Just c -> Just c
                  Nothing -> gaugeAt px py (h - 26) combinePct (88, 178, 255)
          (r1, g1, b1)
            | isBezel = (74, 48, 30)
            | isInnerTrim = (196, 168, 118)
            | otherwise =
                let (br, bg', bb)
                      | inTopBar || inBotBar =
                          (blend sR 14 195, blend sG 20 195, blend sB 32 195)
                      | otherwise = (sR, sG, sB)
                 in case gCol of
                      Just (gr, gg, gb, ga) -> (blend br gr ga, blend bg' gg ga, blend bb gb ga)
                      Nothing -> (br, bg', bb)
          (rF, gF, bF) = case Map.lookup (px, py) textAlphaMap of
            Just (ta, (tr, tg, tb)) -> (blend r1 tr ta, blend g1 tg ta, blend b1 tb ta)
            Nothing -> (r1, g1, b1)
       in case ch of
            0 -> rF
            1 -> gF
            2 -> bF
            _ -> 255
