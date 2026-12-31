-- | Pure uncompressed DX10 `.dds` (2D/3D + BC3/BC7) & StoneAge 40B `.texture` decoder (`IO 0%`).
module Ubx.Render.TextureBinary
  ( DdsTexFormat (..)
  , DecodedDds (..)
  , decodeDdsBytes
  , decodeStoneAgeTextureBytes
  , packCloudAndNoise3dRgba8
  , quantizeR32fToR8
  , ddsMip0ByteSize
  )
where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.Text (Text)
import Data.Word (Word32, Word8)
import GHC.Float (castWord32ToFloat)

data DdsTexFormat
  = DdsR8Unorm
  | DdsR32Float
  | DdsRgba8Unorm
  | DdsRgba8Srgb
  | DdsRgba16Float
  | DdsRgba32Float
  | DdsBc1Unorm
  | DdsBc3Unorm
  | DdsBc7Unorm
  deriving stock (Eq, Ord, Show)

data DecodedDds = DecodedDds
  { ddWidth :: !Word32
  , ddHeight :: !Word32
  , ddDepth :: !Word32
  , ddMipCount :: !Word32
  , ddIs3D :: !Bool
  , ddFormat :: !DdsTexFormat
  , ddMip0Bytes :: !ByteString
  }
  deriving stock (Eq, Show)

readU32LE :: ByteString -> Int -> Word32
readU32LE bs off =
  let b i = fromIntegral (BS.index bs (off + i)) :: Word32
   in b 0
        .|. (b 1 `shiftL` 8)
        .|. (b 2 `shiftL` 16)
        .|. (b 3 `shiftL` 24)

ddsMip0ByteSize :: DdsTexFormat -> Word32 -> Word32 -> Word32 -> Int
ddsMip0ByteSize fmt w h d =
  let wi = fromIntegral (max 1 w) :: Int
      hi = fromIntegral (max 1 h) :: Int
      di = fromIntegral (max 1 d) :: Int
      bw = (wi + 3) `div` 4
      bh = (hi + 3) `div` 4
   in case fmt of
        DdsR8Unorm -> wi * hi * di
        DdsR32Float -> wi * hi * di * 4
        DdsRgba8Unorm -> wi * hi * di * 4
        DdsRgba8Srgb -> wi * hi * di * 4
        DdsRgba16Float -> wi * hi * di * 8
        DdsRgba32Float -> wi * hi * di * 16
        DdsBc1Unorm -> bw * bh * di * 8
        DdsBc3Unorm -> bw * bh * di * 16
        DdsBc7Unorm -> bw * bh * di * 16

dxgiToFormat :: Word32 -> Either Text DdsTexFormat
dxgiToFormat 2 = Right DdsRgba32Float
dxgiToFormat 10 = Right DdsRgba16Float
dxgiToFormat 28 = Right DdsRgba8Unorm
dxgiToFormat 29 = Right DdsRgba8Srgb
dxgiToFormat 41 = Right DdsR32Float
dxgiToFormat 61 = Right DdsR8Unorm
dxgiToFormat 71 = Right DdsBc1Unorm
dxgiToFormat 77 = Right DdsBc3Unorm
dxgiToFormat 98 = Right DdsBc7Unorm
dxgiToFormat _ = Left "unsupported DXGI format in DDS DX10 header"

decodeDdsBytes :: ByteString -> Either Text DecodedDds
decodeDdsBytes bs
  | BS.length bs < 128 = Left "DDS buffer smaller than 128-byte header"
  | BS.take 4 bs /= "DDS " = Left "invalid DDS magic"
  | otherwise = do
      let h = readU32LE bs 12
          w = readU32LE bs 16
          rawDepth = readU32LE bs 24
          rawMips = readU32LE bs 28
          caps2 = readU32LE bs 112
          fourcc = BS.take 4 (BS.drop 84 bs)
          is3dFlag = (caps2 .|. 0x00200000) == caps2 && rawDepth > 1
      (fmt, dataOff, is3dDim) <-
        if fourcc == "DX10"
          then do
            if BS.length bs < 148
              then Left "truncated DDS DX10 extended header"
              else do
                f <- dxgiToFormat (readU32LE bs 128)
                let resDim = readU32LE bs 132
                Right (f, 148, resDim == 4 || is3dFlag)
          else case fourcc of
            "DXT1" -> Right (DdsBc1Unorm, 128, is3dFlag)
            "DXT5" -> Right (DdsBc3Unorm, 128, is3dFlag)
            _ ->
              let bpp = readU32LE bs 88
               in case bpp of
                    32 -> Right (DdsRgba8Unorm, 128, is3dFlag)
                    8 -> Right (DdsR8Unorm, 128, is3dFlag)
                    _ -> Left "unsupported legacy DDS pixel format"
      let d = if is3dDim then max 1 rawDepth else 1
          mips = max 1 rawMips
          expected = ddsMip0ByteSize fmt w h d
          avail = BS.length bs - dataOff
      if avail < expected
        then Left "truncated DDS mip 0 payload"
        else
          Right
            DecodedDds
              { ddWidth = max 1 w
              , ddHeight = max 1 h
              , ddDepth = d
              , ddMipCount = mips
              , ddIs3D = is3dDim
              , ddFormat = fmt
              , ddMip0Bytes = BS.take expected (BS.drop dataOff bs)
              }

-- | Fallback decoder for raw 40-byte header StoneAge `.texture` files.
decodeStoneAgeTextureBytes :: ByteString -> Either Text DecodedDds
decodeStoneAgeTextureBytes bs
  | BS.length bs < 40 = Left "StoneAge .texture shorter than 40-byte header"
  | otherwise = do
      let w = max 1 (readU32LE bs 0)
          h = max 1 (readU32LE bs 4)
          d = max 1 (readU32LE bs 8)
          texFmt = readU32LE bs 16
          fmt = case texFmt of
            1 -> DdsR32Float
            2 -> DdsRgba16Float
            3 -> DdsRgba32Float
            _ -> DdsRgba8Unorm
          payload = BS.drop 40 bs
          need = ddsMip0ByteSize fmt w h d
      if BS.length payload < need
        then Left "truncated StoneAge .texture payload"
        else
          Right
            DecodedDds
              { ddWidth = w
              , ddHeight = h
              , ddDepth = d
              , ddMipCount = 1
              , ddIs3D = d > 1
              , ddFormat = fmt
              , ddMip0Bytes = BS.take need payload
              }

quantizeR32fToR8 :: ByteString -> ByteString
quantizeR32fToR8 bs =
  let n = BS.length bs `div` 4
      toByte i =
        let v = castWord32ToFloat (readU32LE bs (i * 4))
            c = max 0.0 (min 1.0 v)
         in round (c * 255.0) :: Word8
   in BS.pack [toByte i | i <- [0 .. n - 1]]

-- | Pack `cloud_3d` (R) + `noise_3d` (G) into a single `RGBA8` 3D volume texture.
packCloudAndNoise3dRgba8 :: DecodedDds -> Maybe DecodedDds -> Either Text ByteString
packCloudAndNoise3dRgba8 cloudTex mNoise = do
  let extractR :: DecodedDds -> Either Text ByteString
      extractR tex = case tex.ddFormat of
        DdsR8Unorm -> Right tex.ddMip0Bytes
        DdsR32Float -> Right (quantizeR32fToR8 tex.ddMip0Bytes)
        DdsRgba8Unorm ->
          Right
            (BS.pack [BS.index tex.ddMip0Bytes (i * 4) | i <- [0 .. (BS.length tex.ddMip0Bytes `div` 4) - 1]])
        _ -> Left "cloud/noise 3D texture must be R8_UNORM, R32_SFLOAT, or RGBA8_UNORM"
  cr <- extractR cloudTex
  let total = fromIntegral (cloudTex.ddWidth * cloudTex.ddHeight * cloudTex.ddDepth) :: Int
      noiseR = case mNoise of
        Just nt
          | nt.ddWidth == cloudTex.ddWidth
              && nt.ddHeight == cloudTex.ddHeight
              && nt.ddDepth == cloudTex.ddDepth ->
              fromRight cr (extractR nt)
        _ -> cr
      safeIdx b i = if i < BS.length b then BS.index b i else 0
      (out, _) = BS.unfoldrN (total * 4) gen (0 :: Int)
      gen k =
        let px = k `div` 4
            ch = k `mod` 4
            v = case ch of
              0 -> safeIdx cr px
              1 -> safeIdx noiseR px
              2 -> safeIdx cr px
              _ -> 255
         in Just (v, k + 1)
  Right out
