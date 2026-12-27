-- | `3x4` (`4 cols x 3 rows`) TemporalFilmstrip sheet compositor with AOV modes (`ADR-011`).
module Ubx.Render.Filmstrip
  ( AovMode (..)
  , FilmstripMeta (..)
  , parseAovMode
  , renderTemporalFilmstrip
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec4 (..))
import Ubx.Core.Schema
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.Types (OffscreenFrameResult (..))
import Ubx.Render.Vk.Offscreen (VkOffscreenRenderer (..), renderOffscreenFrameRgba)

data AovMode
  = AovLit
  | AovDepth
  | AovEntityIdMask
  | AovWireframeBbox
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON AovMode
instance FromJSON AovMode

parseAovMode :: Text -> Maybe AovMode
parseAovMode "lit" = Just AovLit
parseAovMode "depth" = Just AovDepth
parseAovMode "entity_id_mask" = Just AovEntityIdMask
parseAovMode "wireframe_bbox" = Just AovWireframeBbox
parseAovMode _ = Nothing

data FilmstripMeta = FilmstripMeta
  { fmCols :: !Word32
  , fmRows :: !Word32
  , fmTileWidth :: !Word32
  , fmTileHeight :: !Word32
  , fmAovMode :: !Text
  , fmFrameCount :: !Int
  , fmValidationErrorCount :: !Word32
  , fmValidationWarningCount :: !Word32
  , fmAvgGpuFrameMs :: !Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FilmstripMeta
instance FromJSON FilmstripMeta

aovModeLabel :: AovMode -> Text
aovModeLabel AovLit = "lit"
aovModeLabel AovDepth = "depth"
aovModeLabel AovEntityIdMask = "entity_id_mask"
aovModeLabel AovWireframeBbox = "wireframe_bbox"

applyAovPacket :: AovMode -> RenderFramePacket -> RenderFramePacket
applyAovPacket AovLit pkt = pkt
applyAovPacket AovWireframeBbox pkt = pkt
applyAovPacket AovDepth pkt =
  let n = max 1 (length pkt.rfpDraws)
      recolored =
        [ let shade = fromIntegral (i + 1) / fromIntegral (n + 1)
           in d {diBaseColorFactor = Vec4 shade shade shade 1.0}
        | (i, d) <- zip [(0 :: Int) ..] pkt.rfpDraws
        ]
   in pkt {rfpClearColor = Vec4 0.05 0.05 0.05 1.0, rfpDraws = recolored}
applyAovPacket AovEntityIdMask pkt =
  let palette =
        [ Vec4 0.92 0.22 0.22 1.0
        , Vec4 0.22 0.85 0.35 1.0
        , Vec4 0.22 0.55 0.95 1.0
        , Vec4 0.95 0.82 0.18 1.0
        , Vec4 0.85 0.32 0.88 1.0
        , Vec4 0.22 0.88 0.85 1.0
        ]
      recolored =
        [ d {diBaseColorFactor = palette !! (i `mod` length palette)}
        | (i, d) <- zip [(0 :: Int) ..] pkt.rfpDraws
        ]
   in pkt {rfpClearColor = Vec4 0.02 0.02 0.02 1.0, rfpDraws = recolored}

-- | Composites 12 frames (`4 cols x 3 rows`) into a single PNG sheet.
renderTemporalFilmstrip ::
  VkOffscreenRenderer ->
  AovMode ->
  [RenderFramePacket] ->
  IO (ByteString, FilmstripMeta)
renderTemporalFilmstrip renderer aov packets = do
  let cols = 4 :: Int
      rows = 3 :: Int
      maxTiles = cols * rows
      tileW = fromIntegral renderer.vorWidth :: Int
      tileH = fromIntegral renderer.vorHeight :: Int
      selected = take maxTiles packets
  rendered <- mapM (renderOffscreenFrameRgba renderer . applyAovPacket aov) selected
  let sheetW = cols * tileW
      sheetH = rows * tileH
      pixelAt tileIdx px py
        | tileIdx >= length rendered = (18, 22, 28, 255)
        | otherwise =
            let (_, rgba) = rendered !! tileIdx
                off = (py * tileW + px) * 4
                r = rgba VS.! off
                g = rgba VS.! (off + 1)
                b = rgba VS.! (off + 2)
                a = rgba VS.! (off + 3)
             in case aov of
                  AovWireframeBbox ->
                    let isBorder = px < 2 || py < 2 || px >= tileW - 2 || py >= tileH - 2
                     in if isBorder then (242, 184, 52, 255) else (r, g, b, a)
                  _ ->
                    let isBorder = px == 0 || py == 0
                     in if isBorder then (40, 50, 68, 255) else (r, g, b, a)
      sheetBytes :: VS.Vector Word8
      sheetBytes =
        VS.generate (sheetW * sheetH * 4) $ \i ->
          let pIdx = i `div` 4
              ch = i `mod` 4
              sy = pIdx `div` sheetW
              sx = pIdx `mod` sheetW
              tx = sx `div` tileW
              ty = sy `div` tileH
              lx = sx `mod` tileW
              ly = sy `mod` tileH
              (r, g, b, a) = pixelAt (ty * cols + tx) lx ly
           in case ch of
                0 -> r
                1 -> g
                2 -> b
                _ -> a
      png = encodeRgba8Png (fromIntegral sheetW) (fromIntegral sheetH) sheetBytes
      tels = map (ofrTelemetry . fst) rendered
      errCnt = if null tels then 0 else maximum (map (.ortValidationErrors) tels)
      warnCnt = if null tels then 0 else maximum (map (.ortValidationWarnings) tels)
      avgMs = if null tels then 0 else sum (map (.ortGpuFrameMs) tels) / fromIntegral (length tels)
      meta =
        FilmstripMeta
          { fmCols = fromIntegral cols
          , fmRows = fromIntegral rows
          , fmTileWidth = renderer.vorWidth
          , fmTileHeight = renderer.vorHeight
          , fmAovMode = aovModeLabel aov
          , fmFrameCount = length rendered
          , fmValidationErrorCount = errCnt
          , fmValidationWarningCount = warnCnt
          , fmAvgGpuFrameMs = avgMs
          }
  pure (png, meta)
