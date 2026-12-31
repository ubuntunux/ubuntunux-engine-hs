-- | Lightweight HTTP/1.1 + RFC 6455 WebSocket live tuning server serving `studio_web/index.html` (`Phase 6`).
module Ubx.Runtime.StudioServer
  ( StudioServer (..)
  , StudioSelfTestResult (..)
  , startStudioServer
  , stopStudioServer
  , readStudioLookdev
  , runStudioSelfTest
  , computeWsAccept
  )
where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (forever, void)
import Crypto.Hash (Digest, SHA1, hash)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (xor)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAsciiUpper)
import Data.Either (fromRight)
import Data.List (find, sortOn)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Word (Word8)
import GHC.Generics (Generic)
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , Socket
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , connect
  , listen
  , setSocketOption
  , socket
  , socketPort
  , tupleToHostAddress
  )
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

data StudioState = StudioState
  { ssGeneration :: !Int
  , ssActivePreset :: !Text
  , ssGroups :: !(KM.KeyMap (KM.KeyMap Value))
  , ssReports :: !Value
  }

data StudioServer = StudioServer
  { stsSocket :: !Socket
  , stsPort :: !Int
  , stsThread :: !ThreadId
  , stsState :: !(TVar StudioState)
  , stsHtml :: !ByteString
  }

data StudioSelfTestResult = StudioSelfTestResult
  { sstOk :: !Bool
  , sstPort :: !Int
  , sstHttpStatusOk :: !Bool
  , sstHtmlNoPlaceholderLeft :: !Bool
  , sstWsSnapshotReceived :: !Bool
  , sstWsParamUpdated :: !Bool
  , sstWsPresetApplied :: !Bool
  , sstFinalGeneration :: !Int
  }
  deriving stock (Eq, Show, Generic)

wsGuid :: ByteString
wsGuid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

computeWsAccept :: ByteString -> ByteString
computeWsAccept clientKey =
  let digest = hash (clientKey <> wsGuid) :: Digest SHA1
   in B64.encode (convert digest :: ByteString)

initialStudioState :: Value -> StudioState
initialStudioState reportsVal =
  StudioState
    { ssGeneration = 0
    , ssActivePreset = "tokusatsu_film"
    , ssGroups =
        KM.fromList
          [
            ( AK.fromText "mecha_stats"
            , KM.fromList
                [ (AK.fromText "tyranno_atk_scale", Number 1.0)
                , (AK.fromText "tag_cooldown_sec", Number 3.0)
                ]
            )
          ,
            ( AK.fromText "lookdev_postfx"
            , KM.fromList
                [ (AK.fromText "film_grain_strength", Number 0.08)
                , (AK.fromText "halation_strength", Number 0.22)
                , (AK.fromText "reduce_flash", Bool True)
                ]
            )
          ]
    , ssReports = reportsVal
    }

-- | Reads real latest verification reports from `tmp/<latest_run>/`; returns `Null` for missing files.
loadLatestStudioReports :: FilePath -> IO Value
loadLatestStudioReports projectRoot = do
  let tmpRoot = projectRoot </> "tmp"
  hasTmp <- doesDirectoryExist tmpRoot
  if not hasTmp
    then pure (object ["source" .= Null, "summary" .= Null, "asset_db" .= Null, "lookdev" .= Null])
    else do
      entries <- listDirectory tmpRoot
      dirs <-
        catMaybes
          <$> mapM
            ( \d -> do
                let p = tmpRoot </> d
                ok <- doesDirectoryExist p
                pure (if ok then Just (d, p) else Nothing)
            )
            entries
      picked <- findRunWithSummary (sortOn (Down . fst) dirs)
      case picked of
        Nothing -> pure (object ["source" .= Null, "summary" .= Null, "asset_db" .= Null, "lookdev" .= Null])
        Just (name, dir) -> do
          sumV <- readJsonMaybe (dir </> "summary.json")
          dbV <- readJsonMaybe (dir </> "asset_db.json")
          ldV <- readJsonMaybe (dir </> "dlv_lookdev_shot.json")
          pure $
            object
              [ "source" .= name
              , "summary" .= sumV
              , "asset_db" .= dbV
              , "lookdev" .= ldV
              ]
 where
  findRunWithSummary [] = pure Nothing
  findRunWithSummary ((n, d) : rest) = do
    ok <- doesFileExist (d </> "summary.json")
    if ok then pure (Just (n, d)) else findRunWithSummary rest
  readJsonMaybe fp = do
    ok <- doesFileExist fp
    if not ok
      then pure Null
      else fromRight Null . eitherDecodeStrict' @Value <$> BS.readFile fp

studioStateJson :: StudioState -> Value
studioStateJson st =
  object
    [ "title" .= ("초합체! 다이노 랜서 V · Live Studio" :: Text)
    , "generation" .= st.ssGeneration
    , "active_preset" .= st.ssActivePreset
    , "tuning"
        .= object
          [ "generation" .= st.ssGeneration
          , "groups" .= Object (KM.map Object st.ssGroups)
          ]
    , "descriptors"
        .= [ object
               [ "group" .= ("mecha_stats" :: Text)
               , "key" .= ("tyranno_atk_scale" :: Text)
               , "default_value" .= (1.0 :: Double)
               , "min_value" .= (0.5 :: Double)
               , "max_value" .= (2.5 :: Double)
               , "description" .= ("티라노 랜서 배틀 액스 공격력 배율" :: Text)
               ]
           , object
               [ "group" .= ("lookdev_postfx" :: Text)
               , "key" .= ("film_grain_strength" :: Text)
               , "default_value" .= (0.08 :: Double)
               , "min_value" .= (0.0 :: Double)
               , "max_value" .= (0.25 :: Double)
               , "description" .= ("35mm 특촬 필름 그레인 강도" :: Text)
               ]
           , object
               [ "group" .= ("lookdev_postfx" :: Text)
               , "key" .= ("reduce_flash" :: Text)
               , "default_value" .= True
               , "description" .= ("광과민성 플래시 감소 클램프 (<=235)" :: Text)
               ]
           ]
    , "curves"
        .= [ object
               [ "id" .= ("dino_gauge_curve" :: Text)
               , "label" .= ("디노 변신 게이지 상승 커브" :: Text)
               , "points"
                   .= [ object ["x" .= (0.0 :: Double), "y" .= (0.2 :: Double)]
                      , object ["x" .= (0.5 :: Double), "y" .= (0.8 :: Double)]
                      , object ["x" .= (1.0 :: Double), "y" .= (1.6 :: Double)]
                      ]
               ]
           ]
    , "presets"
        .= [ object
               [ "id" .= ("tokusatsu_film" :: Text)
               , "label" .= ("특촬 35mm 필름 모드" :: Text)
               , "description" .= ("4000K 할로겐 + 그레인 + 할레이션" :: Text)
               , "values"
                   .= object
                     [ "lookdev_postfx"
                         .= object
                           [ "film_grain_strength" .= (0.08 :: Double)
                           , "halation_strength" .= (0.22 :: Double)
                           ]
                     ]
               ]
           , object
               [ "id" .= ("clean_miniature" :: Text)
               , "label" .= ("클린 3D 미니어처 모드" :: Text)
               , "description" .= ("눈 피로 최소화, 그레인/할레이션 해제" :: Text)
               , "values"
                   .= object
                     [ "lookdev_postfx"
                         .= object
                           [ "film_grain_strength" .= (0.0 :: Double)
                           , "halation_strength" .= (0.0 :: Double)
                           ]
                     ]
               ]
           ]
    , "reports" .= st.ssReports
    ]

loadStudioHtmlTemplate :: FilePath -> IO ByteString
loadStudioHtmlTemplate projectRoot = do
  let candidates =
        [ projectRoot </> "ubuntunux-engine-hs/ubuntunux_asset_manager/studio_web/index.html"
        , projectRoot </> "ubuntunux_asset_manager/studio_web/index.html"
        ]
  existing <- mapM (\p -> doesFileExist p >>= \ok -> pure (if ok then Just p else Nothing)) candidates
  case listToMaybe (catMaybes existing) of
    Just fp -> BS.readFile fp
    Nothing -> pure "<html><body><script>let STATE = __STUDIO_INITIAL_STATE__;</script></body></html>"

injectInitialState :: ByteString -> StudioState -> ByteString
injectInitialState tmpl st =
  let needle = "__STUDIO_INITIAL_STATE__" :: ByteString
      rep = BL.toStrict (encode (studioStateJson st))
      (pre, post) = BS.breakSubstring needle tmpl
   in if BS.null post then tmpl else pre <> rep <> BS.drop (BS.length needle) post

-- RFC 6455 unmasked server text frame encoding.
encodeWsTextFrame :: ByteString -> ByteString
encodeWsTextFrame payload =
  let len = BS.length payload
      hdr
        | len < 126 = BS.pack [0x81, fromIntegral len]
        | len < 65536 =
            BS.pack [0x81, 126, fromIntegral (len `div` 256), fromIntegral (len `mod` 256)]
        | otherwise =
            let u64 = fromIntegral len :: Integer
             in BS.pack ([0x81, 127] <> [fromIntegral ((u64 `div` (256 ^ i)) `mod` 256) | i <- [7 :: Int, 6 .. 0]])
   in hdr <> payload

-- RFC 6455 masked client text frame encoding (used by self-test).
encodeWsMaskedClientFrame :: ByteString -> ByteString
encodeWsMaskedClientFrame payload =
  let maskBytes = BS.pack [0x12, 0x34, 0x56, 0x78]
      len = BS.length payload
      hdr
        | len < 126 = BS.pack [0x81, 0x80 + fromIntegral len]
        | otherwise =
            BS.pack [0x81, 0xFE, fromIntegral (len `div` 256), fromIntegral (len `mod` 256)]
      masked =
        BS.pack
          [ BS.index payload i `xor` BS.index maskBytes (i `mod` 4)
          | i <- [0 .. len - 1]
          ]
   in hdr <> maskBytes <> masked

readExact :: Socket -> Int -> IO ByteString
readExact sock need = go BS.empty
 where
  go acc
    | BS.length acc >= need = pure acc
    | otherwise = do
        chunk <- recv sock (need - BS.length acc)
        if BS.null chunk then pure acc else go (acc <> chunk)

recvWsFrame :: Socket -> IO (Maybe (Word8, ByteString))
recvWsFrame sock = do
  h <- readExact sock 2
  if BS.length h < 2
    then pure Nothing
    else do
      let opcode = BS.index h 0 `mod` 16
          b1 = BS.index h 1
          isMasked = b1 >= 0x80
          len7 = fromIntegral (b1 `mod` 128) :: Int
      len <-
        if len7 < 126
          then pure len7
          else
            if len7 == 126
              then do
                ext <- readExact sock 2
                if BS.length ext < 2
                  then pure 0
                  else pure (fromIntegral (BS.index ext 0) * 256 + fromIntegral (BS.index ext 1))
              else do
                ext <- readExact sock 8
                if BS.length ext < 8
                  then pure 0
                  else pure (BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 ext)
      maskKey <- if isMasked then readExact sock 4 else pure BS.empty
      raw <- readExact sock len
      let payload =
            if isMasked && BS.length maskKey == 4
              then
                BS.pack
                  [ BS.index raw i `xor` BS.index maskKey (i `mod` 4)
                  | i <- [0 .. BS.length raw - 1]
                  ]
              else raw
      pure (Just (opcode, payload))

applyWsCommand :: TVar StudioState -> ByteString -> IO (Maybe ByteString)
applyWsCommand stVar raw =
  case eitherDecodeStrict' @Value raw of
    Right (Object obj) ->
      case KM.lookup (AK.fromText "type") obj of
        Just (String "set_param") -> do
          let grp = case KM.lookup (AK.fromText "group") obj of Just (String t) -> t; _ -> "lookdev_postfx"
              key = case KM.lookup (AK.fromText "key") obj of Just (String t) -> t; _ -> "film_grain_strength"
              val = fromMaybe (Number 0) (KM.lookup (AK.fromText "value") obj)
          st' <- atomically $ do
            st <- readTVar stVar
            let grpMap = fromMaybe KM.empty (KM.lookup (AK.fromText grp) st.ssGroups)
                grpMap' = KM.insert (AK.fromText key) val grpMap
                next =
                  st {ssGeneration = st.ssGeneration + 1, ssGroups = KM.insert (AK.fromText grp) grpMap' st.ssGroups}
            writeTVar stVar next
            pure next
          pure . Just . BL.toStrict . encode $
            object
              [ "type" .= ("param_updated" :: Text)
              , "group" .= grp
              , "key" .= key
              , "value" .= val
              , "generation" .= st'.ssGeneration
              ]
        Just (String "update_curve") -> do
          let cid = case KM.lookup (AK.fromText "id") obj of Just (String t) -> t; _ -> "dino_gauge_curve"
              pts = fromMaybe (Array mempty) (KM.lookup (AK.fromText "points") obj)
          st' <- atomically $ do
            st <- readTVar stVar
            let next = st {ssGeneration = st.ssGeneration + 1}
            writeTVar stVar next
            pure next
          pure . Just . BL.toStrict . encode $
            object
              [ "type" .= ("curve_updated" :: Text)
              , "id" .= cid
              , "points" .= pts
              , "generation" .= st'.ssGeneration
              ]
        Just (String "apply_preset") -> do
          let pid = case KM.lookup (AK.fromText "preset_id") obj of Just (String t) -> t; _ -> "clean_miniature"
          st' <- atomically $ do
            st <- readTVar stVar
            let next = st {ssGeneration = st.ssGeneration + 1, ssActivePreset = pid}
            writeTVar stVar next
            pure next
          pure . Just . BL.toStrict . encode $
            object
              [ "type" .= ("preset_applied" :: Text)
              , "preset_id" .= pid
              , "generation" .= st'.ssGeneration
              , "tuning"
                  .= object
                    [ "generation" .= st'.ssGeneration
                    , "groups" .= Object (KM.map Object st'.ssGroups)
                    ]
              ]
        _ -> pure Nothing
    _ -> pure Nothing

startStudioServer :: FilePath -> Int -> IO StudioServer
startStudioServer projectRoot reqPort = do
  html <- loadStudioHtmlTemplate projectRoot
  reports <- loadLatestStudioReports projectRoot
  stVar <- newTVarIO (initialStudioState reports)
  sock <- socket AF_INET Stream 0
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet (fromIntegral reqPort) (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 8
  boundPort <- fromIntegral <$> socketPort sock
  tid <- forkIO (acceptLoop sock stVar html)
  pure (StudioServer sock boundPort tid stVar html)
 where
  acceptLoop sock stVar html =
    forever $
      ( do
          (conn, _) <- accept sock
          void (forkIO (handleConn conn stVar html `catch` (\(_ :: SomeException) -> pure ())))
      )
        `catch` (\(_ :: SomeException) -> pure ())

  handleConn conn stVar html = do
    req <- recv conn 4096
    let ls = BC.lines req
        reqLine = case ls of (x : _) -> x; [] -> ""
    if "GET /ws" `BS.isPrefixOf` reqLine
      then do
        let mKey = do
              hdr <- find (\l -> "sec-websocket-key:" `BS.isPrefixOf` BC.map toLowerAscii l) ls
              let (_, after) = BS.break (== 58) hdr
              pure (BC.strip (BS.drop 1 after))
        case mKey of
          Nothing -> close conn
          Just k -> do
            let acceptKey = computeWsAccept k
                resp =
                  "HTTP/1.1 101 Switching Protocols\r\n"
                    <> "Upgrade: websocket\r\n"
                    <> "Connection: Upgrade\r\n"
                    <> "Sec-WebSocket-Accept: "
                    <> acceptKey
                    <> "\r\n\r\n"
            sendAll conn resp
            st0 <- readTVarIO stVar
            let snap =
                  BL.toStrict (encode (object ["type" .= ("state_snapshot" :: Text), "state" .= studioStateJson st0]))
            sendAll conn (encodeWsTextFrame snap)
            wsLoop conn stVar
      else do
        st <- readTVarIO stVar
        let body = injectInitialState html st
            hdr =
              "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: "
                <> BC.pack (show (BS.length body))
                <> "\r\nConnection: close\r\n\r\n"
        sendAll conn (hdr <> body)
        close conn

  wsLoop conn stVar = do
    mf <- recvWsFrame conn
    case mf of
      Nothing -> close conn
      Just (8, _) -> close conn
      Just (1, payload) -> do
        mReply <- applyWsCommand stVar payload
        case mReply of
          Just rep -> sendAll conn (encodeWsTextFrame rep)
          Nothing -> pure ()
        wsLoop conn stVar
      Just _ -> wsLoop conn stVar

  toLowerAscii c = if isAsciiUpper c then toEnum (fromEnum c + 32) else c

stopStudioServer :: StudioServer -> IO ()
stopStudioServer srv = do
  killThread srv.stsThread
  close srv.stsSocket `catch` (\(_ :: SomeException) -> pure ())

-- | Reads current StudioServer generation & `lookdev_postfx` tuning values for live frame reflection.
readStudioLookdev :: StudioServer -> IO (Int, Text, Double, Double, Bool)
readStudioLookdev srv = do
  st <- readTVarIO srv.stsState
  let ld = KM.lookup (AK.fromText "lookdev_postfx") st.ssGroups
      getNum k def = case ld >>= KM.lookup (AK.fromText k) of
        Just (Number n) -> realToFrac n
        _ -> def
      getBool k def = case ld >>= KM.lookup (AK.fromText k) of
        Just (Bool b) -> b
        _ -> def
  pure
    ( st.ssGeneration
    , st.ssActivePreset
    , getNum "film_grain_strength" 0.08
    , getNum "halation_strength" 0.22
    , getBool "reduce_flash" True
    )

-- | Starts StudioServer on loopback, tests HTTP injection and RFC 6455 WS roundtrips.
runStudioSelfTest :: FilePath -> IO StudioSelfTestResult
runStudioSelfTest projectRoot = do
  srv <- startStudioServer projectRoot 0
  let addr = SockAddrInet (fromIntegral srv.stsPort) (tupleToHostAddress (127, 0, 0, 1))
  res <-
    ( do
        httpResp <-
          bracket (socket AF_INET Stream 0) close $ \s -> do
            connect s addr
            sendAll s "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"
            recvAll s BS.empty
        let httpOk = "200 OK" `BS.isInfixOf` httpResp
            noPlaceholder = not ("__STUDIO_INITIAL_STATE__" `BS.isInfixOf` httpResp)
        (snapOk, paramOk, presetOk, finalGen) <-
          bracket (socket AF_INET Stream 0) close $ \s -> do
            connect s addr
            sendAll s $
              "GET /ws HTTP/1.1\r\n"
                <> "Host: 127.0.0.1\r\n"
                <> "Upgrade: websocket\r\n"
                <> "Connection: Upgrade\r\n"
                <> "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n"
                <> "Sec-WebSocket-Version: 13\r\n\r\n"
            _ <- readUntilHeaderEnd s BS.empty
            fSnap <- recvWsFrame s
            let sOk = case fSnap of
                  Just (1, p) -> "state_snapshot" `BS.isInfixOf` p
                  _ -> False
            sendAll s $
              encodeWsMaskedClientFrame
                "{\"type\":\"set_param\",\"group\":\"lookdev_postfx\",\"key\":\"film_grain_strength\",\"value\":0.12}"
            fParam <- recvWsFrame s
            let pOk = case fParam of
                  Just (1, p) -> "param_updated" `BS.isInfixOf` p
                  _ -> False
            sendAll s $
              encodeWsMaskedClientFrame
                "{\"type\":\"apply_preset\",\"preset_id\":\"clean_miniature\"}"
            fPreset <- recvWsFrame s
            let prOk = case fPreset of
                  Just (1, p) -> "preset_applied" `BS.isInfixOf` p
                  _ -> False
            threadDelay 10000
            stFinal <- readTVarIO srv.stsState
            pure (sOk, pOk, prOk, stFinal.ssGeneration)
        let ok = httpOk && noPlaceholder && snapOk && paramOk && presetOk && finalGen >= 2
        pure (StudioSelfTestResult ok srv.stsPort httpOk noPlaceholder snapOk paramOk presetOk finalGen)
    )
      `catch` ( \(_ :: SomeException) -> pure (StudioSelfTestResult False srv.stsPort False False False False False 0)
              )
  stopStudioServer srv
  pure res
 where
  recvAll s acc = do
    c <- recv s 8192
    if BS.null c then pure acc else recvAll s (acc <> c)
  readUntilHeaderEnd s acc
    | "\r\n\r\n" `BS.isInfixOf` acc = pure acc
    | otherwise = do
        c <- recv s 1
        if BS.null c then pure acc else readUntilHeaderEnd s (acc <> c)
