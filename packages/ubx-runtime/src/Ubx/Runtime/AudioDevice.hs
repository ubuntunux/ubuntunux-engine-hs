{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}

-- | Real-time spatial `AudioDevice` with bounded STM command queue, voice stealing,
-- equal-power BGM crossfade, 1970s radio bandpass on `BusComms`, `SimAudioRouter`
-- transient tick recording, and automatic headless null-sink fallback (`Phase 9-B`).
module Ubx.Runtime.AudioDevice
  ( AudioBus (..)
  , AudioBusVolumes (..)
  , defaultAudioBusVolumes
  , AudioBackendMode (..)
  , DecodedAudioClip (..)
  , loadClipFromVfs
  , synthesizeClip
  , AudioCommand (..)
  , MixTelemetry (..)
  , AudioDeviceStatus (..)
  , ActiveVoice (..)
  , BgmCrossfadeState (..)
  , AudioMixerState (..)
  , mkAudioMixerState
  , applyAudioCommand
  , mixAudioBlock
  , AudioDevice
  , startAudioDevice
  , sendAudioCommand
  , pumpHeadlessAudioBlock
  , audioDeviceStatus
  , stopAudioDevice
  , AudioRouteEntry (..)
  , SimAudioEvent (..)
  , AudioTransientRecord (..)
  , SimAudioRouter (..)
  , emptySimAudioRouter
  , bindAudioRoute
  , dispatchSimAudioEvent
  , routerTransients
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM
  ( TBQueue
  , atomically
  , isFullTBQueue
  , newTBQueueIO
  , tryReadTBQueue
  , writeTBQueue
  )
import Control.Exception (SomeException, catch)
import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ubx.Core.Math (Vec3 (..), v3Dot, v3Length, v3Sub)
import Ubx.Core.Schema (VirtualAssetIo)
import Ubx.Runtime.Audio (applyRadioBandpass, decodeOggViaVfs, synthesizeToneSamples)

#ifdef UBX_NATIVE_DEVICES
import Data.Vector.Storable.Mutable qualified as VSM
import SDL qualified
#endif

data AudioBus
  = BusMaster
  | BusSfx
  | BusBgm
  | BusVoice
  | BusUi
  | BusComms
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON AudioBus
instance FromJSON AudioBus

data AudioBusVolumes = AudioBusVolumes
  { abvMaster :: !Float
  , abvSfx :: !Float
  , abvBgm :: !Float
  , abvVoice :: !Float
  , abvUi :: !Float
  , abvComms :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AudioBusVolumes
instance FromJSON AudioBusVolumes

defaultAudioBusVolumes :: AudioBusVolumes
defaultAudioBusVolumes = AudioBusVolumes 1.0 0.9 0.7 1.0 0.8 0.9

busVolume :: AudioBus -> AudioBusVolumes -> Float
busVolume BusMaster v = v.abvMaster
busVolume BusSfx v = v.abvSfx
busVolume BusBgm v = v.abvBgm
busVolume BusVoice v = v.abvVoice
busVolume BusUi v = v.abvUi
busVolume BusComms v = v.abvComms

data AudioBackendMode
  = BackendSdlHardware
  | BackendHeadlessNullSink
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON AudioBackendMode
instance FromJSON AudioBackendMode

data DecodedAudioClip = DecodedAudioClip
  { dacSampleRate :: !Int
  , dacChannels :: !Int
  , dacSamples :: !(VU.Vector Float)
  }
  deriving stock (Eq, Show)

loadClipFromVfs :: VirtualAssetIo -> Text -> Int -> IO (Either Text DecodedAudioClip)
loadClipFromVfs vfs path maxSamples = do
  e <- decodeOggViaVfs vfs path maxSamples
  pure (fmap (\(sr, pcm) -> DecodedAudioClip sr 1 pcm) e)

synthesizeClip :: Int -> Float -> Int -> DecodedAudioClip
synthesizeClip frames freqHz sampleRate =
  DecodedAudioClip sampleRate 1 (synthesizeToneSamples frames freqHz (fromIntegral sampleRate))

data AudioCommand
  = CmdPlayOneShot3D !Text !AudioBus !Vec3 !Float !Float
  | CmdCrossfadeBgm !Text !Float !Float
  | CmdSetListener !Vec3 !Vec3 !Vec3
  | CmdSetBusVolumes !AudioBusVolumes
  | CmdStopAll
  deriving stock (Eq, Show)

data MixTelemetry = MixTelemetry
  { mtFramesMixed :: !Int
  , mtActiveVoices :: !Int
  , mtLeftRms :: !Float
  , mtRightRms :: !Float
  , mtPeakDbfs :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON MixTelemetry

data AudioDeviceStatus = AudioDeviceStatus
  { adsBackendMode :: !AudioBackendMode
  , adsDeviceName :: !Text
  , adsSampleRate :: !Int
  , adsChannels :: !Int
  , adsMaxVoices :: !Int
  , adsActiveVoices :: !Int
  , adsVoicesStolen :: !Word64
  , adsTotalFramesMixed :: !Word64
  , adsBgmFading :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AudioDeviceStatus

data ActiveVoice = ActiveVoice
  { avId :: !Word64
  , avClipKey :: !Text
  , avBus :: !AudioBus
  , avCursor :: !Int
  , avLoop :: !Bool
  , avGainL :: !Float
  , avGainR :: !Float
  , avBaseVolume :: !Float
  , avSamples :: !(VU.Vector Float)
  }
  deriving stock (Eq, Show)

data BgmCrossfadeState = BgmCrossfadeState
  { bcsOutgoingId :: !(Maybe Word64)
  , bcsIncomingId :: !(Maybe Word64)
  , bcsTargetVolume :: !Float
  , bcsFadeElapsed :: !Float
  , bcsFadeDuration :: !Float
  }
  deriving stock (Eq, Show)

emptyBgmCrossfade :: BgmCrossfadeState
emptyBgmCrossfade = BgmCrossfadeState Nothing Nothing 1.0 0.0 0.0

bgmIsFading :: BgmCrossfadeState -> Bool
bgmIsFading b = b.bcsFadeDuration > 0.0 && b.bcsFadeElapsed < b.bcsFadeDuration

data AudioMixerState = AudioMixerState
  { amsClips :: !(Map Text DecodedAudioClip)
  , amsSampleRate :: !Int
  , amsMaxVoices :: !Int
  , amsNextVoiceId :: !Word64
  , amsVoices :: ![ActiveVoice]
  , amsVoicesStolen :: !Word64
  , amsTotalFramesMixed :: !Word64
  , amsVolumes :: !AudioBusVolumes
  , amsListenerPos :: !Vec3
  , amsListenerFwd :: !Vec3
  , amsListenerRight :: !Vec3
  , amsBgm :: !BgmCrossfadeState
  }
  deriving stock (Eq, Show)

mkAudioMixerState :: Map Text DecodedAudioClip -> Int -> Int -> AudioMixerState
mkAudioMixerState clips sampleRate maxVoices =
  AudioMixerState
    { amsClips = clips
    , amsSampleRate = max 8000 sampleRate
    , amsMaxVoices = max 1 maxVoices
    , amsNextVoiceId = 1
    , amsVoices = []
    , amsVoicesStolen = 0
    , amsTotalFramesMixed = 0
    , amsVolumes = defaultAudioBusVolumes
    , amsListenerPos = Vec3 0 0 0
    , amsListenerFwd = Vec3 0 0 1
    , amsListenerRight = Vec3 1 0 0
    , amsBgm = emptyBgmCrossfade
    }

computePanGains :: Vec3 -> Vec3 -> Vec3 -> Float -> Float -> (Float, Float)
computePanGains listenerPos listenerRight srcPos volume maxDist =
  let delta = v3Sub srcPos listenerPos
      dist = v3Length delta
      atten =
        if maxDist <= 0.0
          then volume
          else volume * max 0.0 (1.0 - dist / maxDist)
      pan =
        if dist < 1.0e-4
          then 0.0
          else max (-1.0) (min 1.0 (v3Dot delta listenerRight / dist))
      ang = (pan + 1.0) * (pi * 0.25)
   in (atten * cos ang, atten * sin ang)

stealIfFull :: AudioMixerState -> AudioMixerState
stealIfFull st
  | length st.amsVoices < st.amsMaxVoices = st
  | otherwise =
      let (nonBgm, bgm) = partitionBgm st.amsVoices
          dropOldest vs = case vs of
            [] -> []
            (_ : rest) -> rest
          nextVoices =
            if not (null nonBgm)
              then dropOldest nonBgm <> bgm
              else dropOldest st.amsVoices
       in st {amsVoices = nextVoices, amsVoicesStolen = st.amsVoicesStolen + 1}
 where
  partitionBgm = foldr (\v (nb, b) -> if v.avBus == BusBgm then (nb, v : b) else (v : nb, b)) ([], [])

applyAudioCommand :: AudioCommand -> AudioMixerState -> AudioMixerState
applyAudioCommand cmd st = case cmd of
  CmdSetListener pos fwd right ->
    st {amsListenerPos = pos, amsListenerFwd = fwd, amsListenerRight = right}
  CmdSetBusVolumes vols -> st {amsVolumes = vols}
  CmdStopAll -> st {amsVoices = [], amsBgm = emptyBgmCrossfade}
  CmdPlayOneShot3D clipKey bus pos vol maxDist ->
    case Map.lookup clipKey st.amsClips of
      Nothing -> st
      Just clip ->
        let st1 = stealIfFull st
            vid = st1.amsNextVoiceId
            (gL, gR) = computePanGains st1.amsListenerPos st1.amsListenerRight pos vol maxDist
            pcm =
              if bus == BusComms
                then applyRadioBandpass (fromIntegral clip.dacSampleRate) clip.dacSamples
                else clip.dacSamples
            voice = ActiveVoice vid clipKey bus 0 False gL gR vol pcm
         in st1
              { amsNextVoiceId = vid + 1
              , amsVoices = st1.amsVoices <> [voice]
              }
  CmdCrossfadeBgm clipKey targetVol fadeSec ->
    case Map.lookup clipKey st.amsClips of
      Nothing -> st
      Just clip ->
        let oldIn = st.amsBgm.bcsIncomingId
            st1 = stealIfFull st
            vid = st1.amsNextVoiceId
            initVol = if fadeSec <= 1.0e-3 then targetVol else 0.0
            voice = ActiveVoice vid clipKey BusBgm 0 True initVol initVol targetVol clip.dacSamples
            nextBgm =
              BgmCrossfadeState
                { bcsOutgoingId = oldIn
                , bcsIncomingId = Just vid
                , bcsTargetVolume = max 0.0 (min 1.0 targetVol)
                , bcsFadeElapsed = 0.0
                , bcsFadeDuration = max 0.0 fadeSec
                }
         in st1
              { amsNextVoiceId = vid + 1
              , amsVoices = st1.amsVoices <> [voice]
              , amsBgm = nextBgm
              }

advanceBgmFade :: Float -> AudioMixerState -> AudioMixerState
advanceBgmFade dt st =
  let b = st.amsBgm
   in if not (bgmIsFading b)
        then st
        else
          let elapsed = b.bcsFadeElapsed + max 0.0 dt
              t = max 0.0 (min 1.0 (elapsed / max 1.0e-4 b.bcsFadeDuration))
              gOut = b.bcsTargetVolume * cos (t * pi * 0.5)
              gIn = b.bcsTargetVolume * sin (t * pi * 0.5)
              done = elapsed >= b.bcsFadeDuration
              updateVoice v
                | Just v.avId == b.bcsOutgoingId =
                    if done then Nothing else Just (v {avGainL = gOut, avGainR = gOut})
                | Just v.avId == b.bcsIncomingId =
                    Just (v {avGainL = gIn, avGainR = gIn})
                | otherwise = Just v
              nextVoices = foldr (\v acc -> maybe acc (: acc) (updateVoice v)) [] st.amsVoices
              nextBgm =
                if done
                  then b {bcsOutgoingId = Nothing, bcsFadeElapsed = b.bcsFadeDuration, bcsFadeDuration = 0.0}
                  else b {bcsFadeElapsed = elapsed}
           in st {amsVoices = nextVoices, amsBgm = nextBgm}

mixAudioBlock :: Int -> AudioMixerState -> (VU.Vector Float, MixTelemetry, AudioMixerState)
mixAudioBlock frames0 st0 =
  let frames = max 0 frames0
      dt = fromIntegral frames / fromIntegral st0.amsSampleRate
      st1 = advanceBgmFade dt st0
      master = st1.amsVolumes.abvMaster
      sampleAt v i =
        let n = VU.length v.avSamples
         in if n == 0
              then 0.0
              else
                let idx = v.avCursor + i
                 in if v.avLoop
                      then v.avSamples VU.! (idx `mod` n)
                      else if idx < n then v.avSamples VU.! idx else 0.0
      mixFrame i =
        let go l r [] = (max (-1.0) (min 1.0 l), max (-1.0) (min 1.0 r))
            go l r (v : rest) =
              let s = sampleAt v i
                  bv = master * busVolume v.avBus st1.amsVolumes
               in go (l + s * v.avGainL * bv) (r + s * v.avGainR * bv) rest
         in go 0.0 0.0 st1.amsVoices
      interleaved = VU.generate (frames * 2) $ \idx ->
        let (sl, sr) = mixFrame (idx `div` 2)
         in if even idx then sl else sr
      stepVoice v =
        let n = VU.length v.avSamples
            nextCur = v.avCursor + frames
         in if n == 0
              then Nothing
              else
                if v.avLoop
                  then Just (v {avCursor = nextCur `mod` n})
                  else if nextCur < n then Just (v {avCursor = nextCur}) else Nothing
      nextVoices = foldr (\v acc -> maybe acc (: acc) (stepVoice v)) [] st1.amsVoices
      (sumL, sumR, peak) =
        VU.ifoldl'
          ( \(sl, sr, pk) idx val ->
              let pk' = max pk (abs val)
               in if even idx then (sl + val * val, sr, pk') else (sl, sr + val * val, pk')
          )
          (0.0, 0.0, 0.0)
          interleaved
      denom = fromIntegral (max 1 frames) :: Float
      lRms = if frames == 0 then 0.0 else sqrt (sumL / denom)
      rRms = if frames == 0 then 0.0 else sqrt (sumR / denom)
      peakDb = if peak <= 1.0e-6 then -120.0 else 20.0 * logBase 10.0 peak
      tel = MixTelemetry frames (length st1.amsVoices) lRms rRms peakDb
      st2 = st1 {amsVoices = nextVoices, amsTotalFramesMixed = st1.amsTotalFramesMixed + fromIntegral frames}
   in (interleaved, tel, st2)

data AudioDevice = AudioDevice
  { adQueue :: !(TBQueue AudioCommand)
  , adMixer :: !(MVar AudioMixerState)
  , adBackendMode :: !AudioBackendMode
  , adDeviceName :: !Text
  , adCloseAction :: !(IO ())
  }

drainQueue :: TBQueue AudioCommand -> AudioMixerState -> IO AudioMixerState
drainQueue q st0 = do
  mCmd <- atomically (tryReadTBQueue q)
  case mCmd of
    Nothing -> pure st0
    Just cmd -> drainQueue q (applyAudioCommand cmd st0)

pumpMixer ::
  TBQueue AudioCommand -> MVar AudioMixerState -> Int -> IO (VU.Vector Float, MixTelemetry)
pumpMixer q mv frames =
  modifyMVar mv $ \st0 -> do
    st1 <- drainQueue q st0
    let (pcm, tel, st2) = mixAudioBlock frames st1
    pure (st2, (pcm, tel))

startAudioDevice :: Map Text DecodedAudioClip -> Int -> Bool -> IO AudioDevice
startAudioDevice clips maxVoices preferHeadless = do
  q <- newTBQueueIO 256
  mv <- newMVar (mkAudioMixerState clips 48000 maxVoices)
  if preferHeadless
    then pure (AudioDevice q mv BackendHeadlessNullSink "headless_null_sink" (pure ()))
    else tryOpenHardware q mv

tryOpenHardware :: TBQueue AudioCommand -> MVar AudioMixerState -> IO AudioDevice
#ifdef UBX_NATIVE_DEVICES
tryOpenHardware q mv =
  ( do
      SDL.initialize [SDL.InitAudio]
      let spec =
            SDL.OpenDeviceSpec
              { SDL.openDeviceFreq = SDL.Mandate 48000
              , SDL.openDeviceFormat = SDL.Mandate SDL.FloatingNativeAudio
              , SDL.openDeviceChannels = SDL.Mandate SDL.Stereo
              , SDL.openDeviceSamples = 1024
              , SDL.openDeviceCallback = \fmt buf -> case fmt of
                  SDL.FloatingNativeAudio -> do
                    let len = VSM.length buf
                        frames = len `div` 2
                    (pcm, _) <- pumpMixer q mv frames
                    mapM_
                      (\i -> VSM.write buf i (if i < VU.length pcm then pcm VU.! i else 0.0))
                      [0 .. len - 1]
                  _ -> pure ()
              , SDL.openDeviceUsage = SDL.ForPlayback
              , SDL.openDeviceName = Nothing
              }
      (dev, _) <- SDL.openAudioDevice spec
      SDL.setAudioDevicePlaybackState dev SDL.Play
      pure (AudioDevice q mv BackendSdlHardware "sdl2_default" (SDL.closeAudioDevice dev))
  )
    `catch` (\(_ :: SomeException) -> pure (AudioDevice q mv BackendHeadlessNullSink "headless_null_sink" (pure ())))
#else
tryOpenHardware q mv =
  pure (AudioDevice q mv BackendHeadlessNullSink "headless_null_sink" (pure ()))
#endif

sendAudioCommand :: AudioDevice -> AudioCommand -> IO Bool
sendAudioCommand ad cmd = atomically $ do
  full <- isFullTBQueue ad.adQueue
  if full
    then pure False
    else writeTBQueue ad.adQueue cmd >> pure True

pumpHeadlessAudioBlock :: AudioDevice -> Int -> IO MixTelemetry
pumpHeadlessAudioBlock ad frames = snd <$> pumpMixer ad.adQueue ad.adMixer frames

audioDeviceStatus :: AudioDevice -> IO AudioDeviceStatus
audioDeviceStatus ad = do
  st <- readMVar ad.adMixer
  pure
    AudioDeviceStatus
      { adsBackendMode = ad.adBackendMode
      , adsDeviceName = ad.adDeviceName
      , adsSampleRate = st.amsSampleRate
      , adsChannels = 2
      , adsMaxVoices = st.amsMaxVoices
      , adsActiveVoices = length st.amsVoices
      , adsVoicesStolen = st.amsVoicesStolen
      , adsTotalFramesMixed = st.amsTotalFramesMixed
      , adsBgmFading = bgmIsFading st.amsBgm
      }

stopAudioDevice :: AudioDevice -> IO ()
stopAudioDevice ad = ad.adCloseAction `catch` (\(_ :: SomeException) -> pure ())

data AudioRouteEntry = AudioRouteEntry
  { areClipKey :: !Text
  , areBus :: !AudioBus
  , areVolume :: !Float
  , areMaxDistanceM :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AudioRouteEntry
instance FromJSON AudioRouteEntry

data SimAudioEvent = SimAudioEvent
  { saeTick :: !Word64
  , saeEventTag :: !Text
  , saePosition :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

data AudioTransientRecord = AudioTransientRecord
  { atrTick :: !Word64
  , atrEventTag :: !Text
  , atrClipKey :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AudioTransientRecord
instance FromJSON AudioTransientRecord

data SimAudioRouter = SimAudioRouter
  { sarRoutes :: !(Map Text AudioRouteEntry)
  , sarTransients :: ![AudioTransientRecord]
  }
  deriving stock (Eq, Show)

emptySimAudioRouter :: SimAudioRouter
emptySimAudioRouter = SimAudioRouter Map.empty []

bindAudioRoute :: Text -> AudioRouteEntry -> SimAudioRouter -> SimAudioRouter
bindAudioRoute tag entry r = r {sarRoutes = Map.insert tag entry r.sarRoutes}

dispatchSimAudioEvent :: SimAudioEvent -> AudioDevice -> SimAudioRouter -> IO (Bool, SimAudioRouter)
dispatchSimAudioEvent ev dev r = case Map.lookup ev.saeEventTag r.sarRoutes of
  Nothing -> pure (False, r)
  Just entry -> do
    ok <-
      sendAudioCommand
        dev
        (CmdPlayOneShot3D entry.areClipKey entry.areBus ev.saePosition entry.areVolume entry.areMaxDistanceM)
    let rec = AudioTransientRecord ev.saeTick ev.saeEventTag entry.areClipKey
    pure (ok, if ok then r {sarTransients = r.sarTransients <> [rec]} else r)

routerTransients :: SimAudioRouter -> [AudioTransientRecord]
routerTransients = (.sarTransients)
