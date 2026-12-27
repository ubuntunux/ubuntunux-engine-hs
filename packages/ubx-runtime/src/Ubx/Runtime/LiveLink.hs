-- | Lightweight TCP NDJSON Live-Link server for Blender 5.3.1 real-time updates (`ADR-006`).
module Ubx.Runtime.LiveLink
  ( LiveLinkMessage (..)
  , LiveLinkServer (..)
  , startLiveLinkServer
  , stopLiveLinkServer
  , readLiveLinkMessages
  , sendLiveLinkNdjson
  )
where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (SomeException, catch)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Network.Socket
  ( AddrInfo (..)
  , Family (AF_INET)
  , SockAddr (SockAddrInet)
  , Socket
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , connect
  , defaultHints
  , getAddrInfo
  , getSocketName
  , listen
  , openSocket
  , setSocketOption
  , socket
  , socketPort
  , tupleToHostAddress
  )
import Network.Socket.ByteString (recv, sendAll)

data LiveLinkMessage
  = ObjectTransformUpdate {llObject :: !Text, llPos :: ![Float]}
  | LightUpdate {llLight :: !Text, llTempK :: !Float, llIntensity :: !Float}
  | FxParamUpdate {llFx :: !Text, llParam :: !Text, llValue :: !Float}
  | AssetExported {llLogicalPath :: !Text}
  deriving stock (Eq, Show, Generic)

instance ToJSON LiveLinkMessage
instance FromJSON LiveLinkMessage

data LiveLinkServer = LiveLinkServer
  { llsSocket :: !Socket
  , llsPort :: !Int
  , llsThread :: !ThreadId
  , llsMessages :: !(TVar [LiveLinkMessage])
  }

startLiveLinkServer :: Int -> IO LiveLinkServer
startLiveLinkServer reqPort = do
  sock <- socket AF_INET Stream 0
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet (fromIntegral reqPort) (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 8
  boundPort <- fromIntegral <$> socketPort sock
  msgsVar <- newTVarIO []
  tid <- forkIO $ acceptLoop sock msgsVar
  pure (LiveLinkServer sock boundPort tid msgsVar)
 where
  acceptLoop sock msgsVar =
    forever $
      ( do
          (conn, _) <- accept sock
          raw <- recvAll conn ""
          close conn
          let ls = filter (not . BS.null) (BC.lines raw)
          mapM_ (recordLine msgsVar) ls
      )
        `catch` (\(_ :: SomeException) -> pure ())
  recvAll conn acc = do
    chunk <- recv conn 4096
    if BS.null chunk then pure acc else recvAll conn (acc <> chunk)
  recordLine msgsVar line =
    case eitherDecodeStrict' @LiveLinkMessage line of
      Right msg -> atomically (modifyTVar' msgsVar (\xs -> xs <> [msg]))
      Left _ -> pure ()

stopLiveLinkServer :: LiveLinkServer -> IO ()
stopLiveLinkServer srv = do
  killThread srv.llsThread
  close srv.llsSocket `catch` (\(_ :: SomeException) -> pure ())

readLiveLinkMessages :: LiveLinkServer -> IO [LiveLinkMessage]
readLiveLinkMessages srv = readTVarIO srv.llsMessages

-- | Sends one NDJSON LiveLink message over TCP loopback and returns roundtrip duration in ms.
sendLiveLinkNdjson :: Int -> LiveLinkMessage -> IO (Either Text Double)
sendLiveLinkNdjson port msg = do
  t0 <- getCurrentTime
  ( do
      let hints = defaultHints {addrSocketType = Stream}
      addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
      case addrs of
        [] -> pure (Left "failed to resolve 127.0.0.1")
        (addr : _) -> do
          s <- openSocket addr
          connect s (addrAddress addr)
          _ <- getSocketName s
          sendAll s (BL.toStrict (encode msg) <> "\n")
          close s
          t1 <- getCurrentTime
          pure (Right (realToFrac (diffUTCTime t1 t0) * 1000.0))
    )
    `catch` (\(e :: SomeException) -> pure (Left (T.pack (show e))))
