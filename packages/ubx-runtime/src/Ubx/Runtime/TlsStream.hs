-- | Real TLS 1.3 loopback encrypted asset-chunk streaming & wire-level TLS 1.2 rejection
-- test using host OpenSSL 3.x + Ed25519/BLAKE3/LZ4 (`Phase 7-G`).
module Ubx.Runtime.TlsStream
  ( Tls13StreamTestResult (..)
  , runTls13LoopbackStreamTest
  )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, catch)
import Data.Aeson (ToJSON)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , SocketType (Stream)
  , bind
  , close
  , socket
  , socketPort
  , tupleToHostAddress
  )
import System.Directory (createDirectoryIfMissing, findExecutable, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , readProcessWithExitCode
  , terminateProcess
  )
import Ubx.Core.Ids (blake3Hex)
import Ubx.Runtime.Lz4 (lz4Compress)
import Ubx.Runtime.SecurityCache
  ( generateEd25519KeyPair
  , publicKeyBytes
  , signPayloadEd25519
  , verifySignedBlob
  )

data Tls13StreamTestResult = Tls13StreamTestResult
  { tlsOk :: !Bool
  , tlsVersionUsed :: !Text
  , tlsChunkVerified :: !Bool
  , tls12Rejected :: !Bool
  , tlsDetail :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Tls13StreamTestResult

findOpenSsl :: IO (Maybe FilePath)
findOpenSsl = do
  m1 <- findExecutable "openssl"
  case m1 of
    Just p -> pure (Just p)
    Nothing -> findExecutable "/home/ubuntu/anaconda3/bin/openssl"

pickFreePort :: IO Int
pickFreePort = do
  s <- socket AF_INET Stream 0
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  p <- fromIntegral <$> socketPort s
  close s
  pure p

runTls13LoopbackStreamTest :: FilePath -> IO Tls13StreamTestResult
runTls13LoopbackStreamTest workDir = do
  mOssl <- findOpenSsl
  case mOssl of
    Nothing -> pure (Tls13StreamTestResult False "none" False False "openssl not found")
    Just ossl -> do
      createDirectoryIfMissing True workDir
      let cert = workDir </> "cert.pem"
          key = workDir </> "key.pem"
      (rcCert, _, errCert) <-
        readProcessWithExitCode
          ossl
          [ "req"
          , "-x509"
          , "-newkey"
          , "rsa:2048"
          , "-nodes"
          , "-keyout"
          , key
          , "-out"
          , cert
          , "-days"
          , "1"
          , "-subj"
          , "/CN=127.0.0.1"
          ]
          ""
      if rcCert /= ExitSuccess
        then pure (Tls13StreamTestResult False "none" False False ("cert failed: " <> T.pack errCert))
        else do
          kp <- generateEd25519KeyPair
          let pubB = publicKeyBytes kp
              payload = BS.replicate 1024 0x42
              expectedHash = blake3Hex payload
              compressed = lz4Compress payload
              sig = signPayloadEd25519 kp compressed
              wire = B64.encode compressed <> "\n"
          port <- pickFreePort
          let srvProc =
                ( proc
                    ossl
                    [ "s_server"
                    , "-accept"
                    , "127.0.0.1:" <> show port
                    , "-cert"
                    , cert
                    , "-key"
                    , key
                    , "-tls1_3"
                    , "-quiet"
                    , "-naccept"
                    , "2"
                    ]
                )
                  { std_in = CreatePipe
                  , std_out = CreatePipe
                  , std_err = CreatePipe
                  }
          (Just hIn, _, _, ph) <- createProcess srvProc
          tid <- forkIO $ do
            BS.hPut hIn wire `catch` (\(_ :: SomeException) -> pure ())
            hClose hIn `catch` (\(_ :: SomeException) -> pure ())
          threadDelay 250000
          (rc13, out13, _err13) <-
            readProcessWithExitCode
              ossl
              ["s_client", "-connect", "127.0.0.1:" <> show port, "-tls1_3", "-ign_eof"]
              ""
              `catch` (\(e :: SomeException) -> pure (ExitFailure 1, "", show e))
          let lines13 = filter (not . BS.null) (BC.lines (BC.pack out13))
              decodedOk = any (checkChunk pubB expectedHash sig payload) lines13
          (rc12, _out12, _err12) <-
            readProcessWithExitCode
              ossl
              ["s_client", "-connect", "127.0.0.1:" <> show port, "-tls1_2", "-max_protocol", "TLSv1.2"]
              ""
              `catch` (\(e :: SomeException) -> pure (ExitFailure 1, "", show e))
          killThread tid
          terminateProcess ph `catch` (\(_ :: SomeException) -> pure ())
          removeDirectoryRecursive workDir `catch` (\(_ :: SomeException) -> pure ())
          let rej12 = rc12 /= ExitSuccess
              ok = rc13 == ExitSuccess && decodedOk && rej12
          pure
            ( Tls13StreamTestResult
                ok
                "TLSv1.3"
                decodedOk
                rej12
                ("rc13=" <> T.pack (show rc13) <> " rc12=" <> T.pack (show rc12))
            )
 where
  checkChunk pubB expectedHash sig expected line =
    case B64.decode line of
      Left _ -> False
      Right comp -> case verifySignedBlob 65536 pubB expectedHash sig comp of
        Right got -> got == expected
        Left _ -> False
