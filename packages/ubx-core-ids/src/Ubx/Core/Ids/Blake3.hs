-- | Pure Haskell BLAKE3 implementation (32-byte digest, matching the Rust `blake3` crate).
-- Zero C FFI, zero TemplateHaskell, zero IO.
module Ubx.Core.Ids.Blake3
  ( blake3Hash
  , blake3Hex
  , bytesToHex
  )
where

import Data.Bits (rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word64, Word8)

type State8 = (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)

type Block16 =
  ( Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  , Word32
  )

iv0, iv1, iv2, iv3, iv4, iv5, iv6, iv7 :: Word32
iv0 = 0x6A09E667
iv1 = 0xBB67AE85
iv2 = 0x3C6EF372
iv3 = 0xA54FF53A
iv4 = 0x510E527F
iv5 = 0x9B05688C
iv6 = 0x1F83D9AB
iv7 = 0x5BE0CD19

initialCV :: State8
initialCV = (iv0, iv1, iv2, iv3, iv4, iv5, iv6, iv7)

flagChunkStart, flagChunkEnd, flagParent, flagRoot :: Word32
flagChunkStart = 1
flagChunkEnd = 2
flagParent = 4
flagRoot = 8

blockLen, chunkLen :: Int
blockLen = 64
chunkLen = 1024

gFunc ::
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  (Word32, Word32, Word32, Word32)
gFunc a0 b0 c0 d0 mx my =
  let a1 = a0 + b0 + mx
      d1 = rotateR (d0 `xor` a1) 16
      c1 = c0 + d1
      b1 = rotateR (b0 `xor` c1) 12
      a2 = a1 + b1 + my
      d2 = rotateR (d1 `xor` a2) 8
      c2 = c1 + d2
      b2 = rotateR (b1 `xor` c2) 7
   in (a2, b2, c2, d2)
{-# INLINE gFunc #-}

roundFn :: Block16 -> Block16 -> Block16
roundFn
  (s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15)
  (m0, m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15) =
    let (a0, a4, a8, a12) = gFunc s0 s4 s8 s12 m0 m1
        (a1, a5, a9, a13) = gFunc s1 s5 s9 s13 m2 m3
        (a2, a6, a10, a14) = gFunc s2 s6 s10 s14 m4 m5
        (a3, a7, a11, a15) = gFunc s3 s7 s11 s15 m6 m7
        (b0, b5, b10, b15) = gFunc a0 a5 a10 a15 m8 m9
        (b1, b6, b11, b12) = gFunc a1 a6 a11 a12 m10 m11
        (b2, b7, b8, b13) = gFunc a2 a7 a8 a13 m12 m13
        (b3, b4, b9, b14) = gFunc a3 a4 a9 a14 m14 m15
     in (b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15)
{-# INLINE roundFn #-}

permute :: Block16 -> Block16
permute (m0, m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15) =
  (m2, m6, m3, m10, m7, m0, m4, m13, m1, m11, m12, m5, m9, m14, m15, m8)
{-# INLINE permute #-}

compress :: State8 -> Block16 -> Word64 -> Word32 -> Word32 -> State8
compress (c0, c1, c2, c3, c4, c5, c6, c7) m0 counter bLen flags =
  let t0 = fromIntegral counter :: Word32
      t1 = fromIntegral (counter `shiftR` 32) :: Word32
      sInit = (c0, c1, c2, c3, c4, c5, c6, c7, iv0, iv1, iv2, iv3, t0, t1, bLen, flags)
      m1 = permute m0
      m2 = permute m1
      m3 = permute m2
      m4 = permute m3
      m5 = permute m4
      m6 = permute m5
      (s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15) =
        roundFn (roundFn (roundFn (roundFn (roundFn (roundFn (roundFn sInit m0) m1) m2) m3) m4) m5) m6
   in ( s0 `xor` s8
      , s1 `xor` s9
      , s2 `xor` s10
      , s3 `xor` s11
      , s4 `xor` s12
      , s5 `xor` s13
      , s6 `xor` s14
      , s7 `xor` s15
      )

loadWord32LE :: ByteString -> Int -> Word32
loadWord32LE bs off =
  let b i =
        let idx = off + i
         in if idx < BS.length bs then fromIntegral (BS.index bs idx) else 0
   in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
{-# INLINE loadWord32LE #-}

loadBlock16 :: ByteString -> Int -> Block16
loadBlock16 bs off =
  ( loadWord32LE bs (off + 0)
  , loadWord32LE bs (off + 4)
  , loadWord32LE bs (off + 8)
  , loadWord32LE bs (off + 12)
  , loadWord32LE bs (off + 16)
  , loadWord32LE bs (off + 20)
  , loadWord32LE bs (off + 24)
  , loadWord32LE bs (off + 28)
  , loadWord32LE bs (off + 32)
  , loadWord32LE bs (off + 36)
  , loadWord32LE bs (off + 40)
  , loadWord32LE bs (off + 44)
  , loadWord32LE bs (off + 48)
  , loadWord32LE bs (off + 52)
  , loadWord32LE bs (off + 56)
  , loadWord32LE bs (off + 60)
  )

parentBlock :: State8 -> State8 -> Block16
parentBlock (a0, a1, a2, a3, a4, a5, a6, a7) (b0, b1, b2, b3, b4, b5, b6, b7) =
  (a0, a1, a2, a3, a4, a5, a6, a7, b0, b1, b2, b3, b4, b5, b6, b7)

stateToBytes :: State8 -> ByteString
stateToBytes (w0, w1, w2, w3, w4, w5, w6, w7) =
  BL.toStrict . BB.toLazyByteString $
    BB.word32LE w0
      <> BB.word32LE w1
      <> BB.word32LE w2
      <> BB.word32LE w3
      <> BB.word32LE w4
      <> BB.word32LE w5
      <> BB.word32LE w6
      <> BB.word32LE w7

hashChunk :: Word64 -> Bool -> ByteString -> State8
hashChunk chunkIdx isRoot chunk =
  let total = BS.length chunk
      go cv offset =
        let remaining = total - offset
            isFirst = offset == 0
            isLast = remaining <= blockLen
            curLen = if isLast then remaining else blockLen
            flags =
              (if isFirst then flagChunkStart else 0)
                .|. (if isLast then flagChunkEnd else 0)
                .|. (if isLast && isRoot then flagRoot else 0)
            blk = loadBlock16 chunk offset
            cv' = compress cv blk chunkIdx (fromIntegral curLen) flags
         in if isLast then cv' else go cv' (offset + blockLen)
   in go initialCV 0

-- | Compute the 32-byte BLAKE3 digest of a strict 'ByteString'.
blake3Hash :: ByteString -> ByteString
blake3Hash bs
  | BS.length bs <= chunkLen = stateToBytes (hashChunk 0 True bs)
  | otherwise =
      let chunks = splitChunks bs
          indexed = zip [0 :: Word64 ..] chunks
          (stack, lastIdx, lastChunk) = foldChunks [] indexed
          lastCV = hashChunk lastIdx False lastChunk
          rootCV = mergeFinal stack lastCV
       in stateToBytes rootCV
 where
  splitChunks input
    | BS.length input <= chunkLen = [input]
    | otherwise =
        let (h, t) = BS.splitAt chunkLen input
         in h : splitChunks t

  foldChunks stk [(i, c)] = (stk, i, c)
  foldChunks stk ((i, c) : rest) =
    let cv = hashChunk i False c
        stk' = pushCV stk (i + 1) cv
     in foldChunks stk' rest
  foldChunks stk [] = (stk, 0, BS.empty)

  pushCV stk totalChunks cv
    | totalChunks .&. 1 == 0 =
        case stk of
          (leftCV : rest) ->
            let parentCV = compress initialCV (parentBlock leftCV cv) 0 (fromIntegral blockLen) flagParent
             in pushCV rest (totalChunks `shiftR` 1) parentCV
          [] -> [cv]
    | otherwise = cv : stk

  mergeFinal [] cv = cv
  mergeFinal [leftCV] cv =
    compress initialCV (parentBlock leftCV cv) 0 (fromIntegral blockLen) (flagParent .|. flagRoot)
  mergeFinal (leftCV : rest) cv =
    let parentCV = compress initialCV (parentBlock leftCV cv) 0 (fromIntegral blockLen) flagParent
     in mergeFinal rest parentCV

-- | Encode raw bytes as lowercase hexadecimal 'Text'.
bytesToHex :: ByteString -> Text
bytesToHex = TE.decodeUtf8 . BL.toStrict . BB.toLazyByteString . BS.foldl' step mempty
 where
  step acc w = acc <> BB.word8 (hexDigit (w `shiftR` 4)) <> BB.word8 (hexDigit (w .&. 0x0F))
  hexDigit :: Word8 -> Word8
  hexDigit n
    | n < 10 = 48 + n
    | otherwise = 87 + n

-- | Compute the 64-character lowercase hexadecimal BLAKE3 digest.
blake3Hex :: ByteString -> Text
blake3Hex = bytesToHex . blake3Hash
