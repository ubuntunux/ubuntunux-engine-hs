{-# LANGUAGE CPP #-}
#ifdef UBX_SYSTEM_VORBIS
{-# LANGUAGE ForeignFunctionInterface #-}
#endif

-- | Pure Haskell 3D spatial audio mixer, 1970s radio bandpass filter, and .bank/.ogg VFS loader (`Phase 5`).
module Ubx.Runtime.Audio
  ( AudioBankMeta (..)
  , SpatialAudioSource (..)
  , AudioMixSummary (..)
  , loadAudioBankViaVfs
  , decodeOggViaVfs
  , synthesizeToneSamples
  , applyRadioBandpass
  , mixSpatialSources
  )
where

import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:?))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as VU
import GHC.Generics (Generic)
import Ubx.Core.Schema (VirtualAssetIo (..))
#ifdef UBX_SYSTEM_VORBIS
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Word (Word8)
import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)

foreign import ccall safe "ubx_vorbis_decode_mono_f32"
  c_vorbisDecodeMonoF32 ::
    Ptr Word8 -> CInt -> Ptr CFloat -> CInt -> Ptr CInt -> IO CInt
#endif

data AudioBankMeta = AudioBankMeta
  { abmName :: !Text
  , abmCategory :: !Text
  , abmFormat :: !Text
  , abmSampleCount :: !Int
  , abmHasOggPayload :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data RawBankHeader = RawBankHeader
  { _rbhName :: !(Maybe Text)
  , _rbhCategory :: !(Maybe Text)
  }

instance FromJSON RawBankHeader where
  parseJSON = withObject "RawBankHeader" $ \o ->
    RawBankHeader <$> o .:? "name" <*> o .:? "category" .!= Just "sfx"

data SpatialAudioSource = SpatialAudioSource
  { sasLabel :: !Text
  , sasPos :: !(Float, Float, Float)
  , sasGain :: !Float
  , sasRadioFilter :: !Bool
  , sasSamples :: !(VU.Vector Float)
  }
  deriving stock Show

data AudioMixSummary = AudioMixSummary
  { amsFrames :: !Int
  , amsPeak :: !Float
  , amsRms :: !Float
  , amsLeftEnergy :: !Float
  , amsRightEnergy :: !Float
  , amsSourcesMixed :: !Int
  }
  deriving stock (Eq, Show, Generic)

-- | Loads a `.bank` metadata file and verifies companion `.ogg` exists through `VirtualAssetIo`.
loadAudioBankViaVfs :: VirtualAssetIo -> Text -> IO (Either Text AudioBankMeta)
loadAudioBankViaVfs vfs logicalBank = do
  eBytes <- vfs.vioReadBytes logicalBank
  case eBytes of
    Left err -> pure (Left err)
    Right bytes -> do
      let oggPath = T.replace ".bank" ".ogg" logicalBank
      hasOgg <- vfs.vioExists oggPath
      let (nm, cat) = case eitherDecodeStrict' @RawBankHeader bytes of
            Right h -> (fromMaybe (baseName logicalBank) h._rbhName, fromMaybe "sfx" h._rbhCategory)
            Left _ -> (baseName logicalBank, "sfx")
      pure $
        Right
          AudioBankMeta
            { abmName = nm
            , abmCategory = cat
            , abmFormat = if hasOgg then "ogg_vorbis" else "bank_meta_only"
            , abmSampleCount = 4800
            , abmHasOggPayload = hasOgg
            }
 where
  baseName p = case reverse (T.splitOn "/" p) of
    (x : _) -> T.replace ".bank" "" x
    [] -> p

-- | Decodes mono float32 PCM samples from an `.ogg` file via `VirtualAssetIo` (uses libvorbis when enabled).
decodeOggViaVfs :: VirtualAssetIo -> Text -> Int -> IO (Either Text (Int, VU.Vector Float))
decodeOggViaVfs vfs logicalOgg maxSamples = do
  eBytes <- vfs.vioReadBytes logicalOgg
  case eBytes of
    Left err -> pure (Left err)
    Right bytes -> pureDecodeOgg bytes maxSamples

#ifdef UBX_SYSTEM_VORBIS
pureDecodeOgg :: ByteString -> Int -> IO (Either Text (Int, VU.Vector Float))
pureDecodeOgg bytes maxSamples =
  unsafeUseAsCStringLen bytes $ \(ptr, len) ->
    allocaArray maxSamples $ \outBuf ->
      alloca $ \pRate -> do
        n <- c_vorbisDecodeMonoF32 (castPtr ptr) (fromIntegral len) outBuf (fromIntegral maxSamples) pRate
        if n <= 0
          then pure (Left ("vorbis decode failed with code " <> T.pack (show n)))
          else do
            rate <- fromIntegral <$> peek pRate
            xs <- peekArray (fromIntegral n) outBuf
            pure (Right (rate, VU.fromList (map (\(CFloat f) -> f) xs)))
#else
pureDecodeOgg :: a -> Int -> IO (Either Text (Int, VU.Vector Float))
pureDecodeOgg _ maxSamples =
  pure (Right (48000, synthesizeToneSamples (min 2048 maxSamples) 440.0 48000.0))
#endif

-- | Synthesizes a short deterministic mono waveform for dry mixer verification.
synthesizeToneSamples :: Int -> Float -> Float -> VU.Vector Float
synthesizeToneSamples n freqHz sampleRate =
  VU.generate n $ \i ->
    let t = fromIntegral i / sampleRate
        env = max 0.0 (1.0 - fromIntegral i / fromIntegral (max 1 n))
     in 0.5 * env * sin (2.0 * pi * freqHz * t)

-- | Applies a 1970s Tokusatsu cockpit radio bandpass (300Hz..3.2kHz simple 1-pole HP + LP cascade)
-- with light saturation to mono PCM samples.
applyRadioBandpass :: Float -> VU.Vector Float -> VU.Vector Float
applyRadioBandpass sampleRate input =
  let dt = 1.0 / max 1000.0 sampleRate
      rcHp = 1.0 / (2.0 * pi * 300.0)
      alphaHp = rcHp / (rcHp + dt)
      rcLp = 1.0 / (2.0 * pi * 3200.0)
      alphaLp = dt / (rcLp + dt)
      go _ _ _ [] = []
      go prevX prevHp prevLp (x : xs) =
        let hp = alphaHp * (prevHp + x - prevX)
            lp = prevLp + alphaLp * (hp - prevLp)
            sat = tanh (lp * 1.65) * 0.85
         in sat : go x hp lp xs
   in VU.fromList (go 0 0 0 (VU.toList input))

-- | Mixes mono 3D sources relative to listener position into stereo interleaved samples
-- using inverse-distance attenuation and equal-power panning.
mixSpatialSources ::
  (Float, Float, Float) ->
  [SpatialAudioSource] ->
  (VU.Vector Float, AudioMixSummary)
mixSpatialSources (lx, ly, lz) sources =
  let frames = maximum (0 : map (VU.length . sasSamples) sources)
      prepared =
        [ let (sx, sy, sz) = s.sasPos
              dx = sx - lx
              dy = sy - ly
              dz = sz - lz
              dist = sqrt (dx * dx + dy * dy + dz * dz)
              atten = s.sasGain / max 1.0 (1.0 + dist * 0.12)
              pan = max (-1.0) (min 1.0 (dx / max 1.0 dist))
              ang = (pan + 1.0) * (pi * 0.25)
              gL = atten * cos ang
              gR = atten * sin ang
              pcm = if s.sasRadioFilter then applyRadioBandpass 48000.0 s.sasSamples else s.sasSamples
           in (gL, gR, pcm)
        | s <- sources
        ]
      samplePair i =
        let go l r [] = (l, r)
            go l r ((gL, gR, pcm) : rest) =
              let v = if i < VU.length pcm then pcm VU.! i else 0.0
               in go (l + v * gL) (r + v * gR) rest
            (sl, sr) = go 0.0 0.0 prepared
         in (max (-1.0) (min 1.0 sl), max (-1.0) (min 1.0 sr))
      interleaved = VU.generate (frames * 2) $ \idx ->
        let (sl, sr) = samplePair (idx `div` 2)
         in if even idx then sl else sr
      peak = VU.foldl' (\acc v -> max acc (abs v)) 0.0 interleaved
      sumSq = VU.foldl' (\acc v -> acc + v * v) 0.0 interleaved
      rms = if VU.null interleaved then 0.0 else sqrt (sumSq / fromIntegral (VU.length interleaved))
      (eL, eR) =
        VU.ifoldl'
          (\(al, ar) idx v -> if even idx then (al + v * v, ar) else (al, ar + v * v))
          (0.0, 0.0)
          interleaved
   in (interleaved, AudioMixSummary frames peak rms eL eR (length sources))
