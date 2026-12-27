-- | Pure Haskell LZ4 block codec (`lz4_flex`-compatible raw block format)
-- with mandatory max-output decompression-bomb protection (`ADR-010`).
module Ubx.Runtime.Lz4
  ( lz4Compress
  , lz4DecompressMax
  )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, toLazyByteString, word8)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Word (Word8)

-- | Compresses raw bytes as an LZ4 block using literal runs + simple match search.
-- Always produces valid LZ4 block output decoded identically by standard LZ4 decoders.
lz4Compress :: ByteString -> ByteString
lz4Compress input
  | BS.null input = BS.empty
  | otherwise = BL.toStrict (toLazyByteString (encodeAt 0 0))
 where
  len = BS.length input
  encodeAt :: Int -> Int -> Builder
  encodeAt pos anchor
    | pos + 12 >= len = emitLastLiterals (BS.drop anchor input)
    | otherwise =
        case findMatch pos of
          Nothing -> encodeAt (pos + 1) anchor
          Just (off, mLen) ->
            let lits = BS.take (pos - anchor) (BS.drop anchor input)
                nextPos = pos + mLen
             in emitSequence lits off mLen <> encodeAt nextPos nextPos

  findMatch :: Int -> Maybe (Int, Int)
  findMatch pos =
    let maxBack = min 65535 pos
        step d
          | d > maxBack = Nothing
          | match4 (pos - d) pos =
              let ml = extendMatch (pos - d + 4) (pos + 4) 4
               in Just (d, ml)
          | otherwise = step (d + 1)
     in if maxBack < 1 then Nothing else step 1

  match4 :: Int -> Int -> Bool
  match4 a b =
    b + 4 <= len
      && BS.index input a == BS.index input b
      && BS.index input (a + 1) == BS.index input (b + 1)
      && BS.index input (a + 2) == BS.index input (b + 2)
      && BS.index input (a + 3) == BS.index input (b + 3)

  extendMatch :: Int -> Int -> Int -> Int
  extendMatch a b acc
    | b + 5 >= len = acc
    | BS.index input a == BS.index input b = extendMatch (a + 1) (b + 1) (acc + 1)
    | otherwise = acc

  emitLenExtra :: Int -> Builder
  emitLenExtra n
    | n < 255 = word8 (fromIntegral n)
    | otherwise = word8 255 <> emitLenExtra (n - 255)

  emitLiteralsHeader :: Int -> Int -> Builder
  emitLiteralsHeader litLen matchNib =
    let lNib = min 15 litLen
        tok = fromIntegral ((lNib `shiftL` 4) .|. (matchNib .&. 0x0F)) :: Word8
     in word8 tok <> if litLen >= 15 then emitLenExtra (litLen - 15) else mempty

  emitLastLiterals :: ByteString -> Builder
  emitLastLiterals lits =
    emitLiteralsHeader (BS.length lits) 0 <> foldMap word8 (BS.unpack lits)

  emitSequence :: ByteString -> Int -> Int -> Builder
  emitSequence lits off mLen =
    let mCode = mLen - 4
        mNib = min 15 mCode
        offLo = fromIntegral (off .&. 0xFF) :: Word8
        offHi = fromIntegral ((off `shiftR` 8) .&. 0xFF) :: Word8
     in emitLiteralsHeader (BS.length lits) mNib
          <> foldMap word8 (BS.unpack lits)
          <> word8 offLo
          <> word8 offHi
          <> if mCode >= 15 then emitLenExtra (mCode - 15) else mempty

-- | Decompresses an LZ4 block while strictly enforcing @maxOutBytes@ against zip bombs.
lz4DecompressMax :: Int -> ByteString -> Either Text ByteString
lz4DecompressMax maxOutBytes src
  | maxOutBytes < 0 = Left "lz4 maxOutBytes must be non-negative"
  | BS.null src = Right BS.empty
  | otherwise = BS.pack . reverse <$> go 0 [] 0
 where
  srcLen = BS.length src

  readByte :: Int -> Either Text (Word8, Int)
  readByte i
    | i >= srcLen = Left "lz4 truncated input"
    | otherwise = Right (BS.index src i, i + 1)

  readExtra :: Int -> Int -> Either Text (Int, Int)
  readExtra acc i = do
    (b, i') <- readByte i
    let acc' = acc + fromIntegral b
    if acc' > maxOutBytes + 16
      then Left "lz4 decompression length exceeds safety cap"
      else
        if b == 255
          then readExtra acc' i'
          else Right (acc', i')

  go :: Int -> [Word8] -> Int -> Either Text [Word8]
  go i revOut outLen
    | i >= srcLen = Right revOut
    | otherwise = do
        (tok, i1) <- readByte i
        let litNib = fromIntegral (tok `shiftR` 4)
            matNib = fromIntegral (tok .&. 0x0F)
        (litLen, i2) <- if litNib == 15 then readExtra 15 i1 else Right (litNib, i1)
        let outLen1 = outLen + litLen
        if outLen1 > maxOutBytes
          then Left "lz4 decompression bomb detected (literal run exceeds maxOutBytes)"
          else
            if i2 + litLen > srcLen
              then Left "lz4 truncated literal run"
              else
                let litBytes = BS.unpack (BS.take litLen (BS.drop i2 src))
                    revOut1 = reverse litBytes <> revOut
                    i3 = i2 + litLen
                 in if i3 == srcLen
                      then Right revOut1
                      else do
                        (lo, i4) <- readByte i3
                        (hi, i5) <- readByte i4
                        let off = fromIntegral lo + (fromIntegral hi `shiftL` 8)
                        if off == 0 || off > outLen1
                          then Left "lz4 invalid match offset"
                          else do
                            (mLenExtra, i6) <- if matNib == 15 then readExtra 15 i5 else Right (matNib, i5)
                            let mLen = mLenExtra + 4
                                outLen2 = outLen1 + mLen
                            if outLen2 > maxOutBytes
                              then Left "lz4 decompression bomb detected (match exceeds maxOutBytes)"
                              else
                                let revOut2 = copyMatch off mLen revOut1
                                 in go i6 revOut2 outLen2

  copyMatch :: Int -> Int -> [Word8] -> [Word8]
  copyMatch _ 0 revOut = revOut
  copyMatch off k revOut =
    let b = revOut !! (off - 1)
     in copyMatch off (k - 1) (b : revOut)
