-- | UDP `(Tick, PlayerId, InputFrame)` 3-player Co-op rollback buffer & upload validator (`Phase 5`).
module Ubx.Runtime.NetRollback
  ( NetInputPacket (..)
  , RollbackState (..)
  , RollbackSmokeResult (..)
  , maxUploadPacketBytes
  , validateUploadPacket
  , emptyRollbackState
  , ingestNetInput
  , runUdpRollbackSmoke
  )
where

import Control.Exception (SomeException, bracket, catch)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , SocketType (Datagram)
  , bind
  , close
  , socket
  , socketPort
  , tupleToHostAddress
  )
import Network.Socket.ByteString (recvFrom, sendTo)

data NetInputPacket = NetInputPacket
  { nipTick :: !Word64
  , nipPlayerId :: !Word32
  , nipButtons :: !Word32
  , nipMoveX :: !Float
  , nipMoveZ :: !Float
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NetInputPacket
instance FromJSON NetInputPacket

data RollbackState = RollbackState
  { rbCurrentTick :: !Word64
  , rbHistory :: !(Map (Word64, Word32) NetInputPacket)
  , rbRollbacksTriggered :: !Int
  , rbLastRollbackTick :: !(Maybe Word64)
  }
  deriving stock (Eq, Show, Generic)

data RollbackSmokeResult = RollbackSmokeResult
  { rsrPacketsReceived :: !Int
  , rsrRollbackTriggered :: !Bool
  , rsrRollbackTick :: !(Maybe Word64)
  , rsrUploadRejectedOversize :: !Bool
  , rsrUploadRejectedInvalidPlayer :: !Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RollbackSmokeResult

maxUploadPacketBytes :: Int
maxUploadPacketBytes = 512

-- | Security gate for inbound UDP/network payloads (size cap + 3-player Co-op ID bounds).
validateUploadPacket :: ByteString -> Either Text NetInputPacket
validateUploadPacket bs
  | BS.length bs > maxUploadPacketBytes = Left "packet exceeds maxUploadPacketBytes (512)"
  | otherwise = case eitherDecodeStrict' @NetInputPacket bs of
      Left _ -> Left "invalid NetInputPacket JSON"
      Right pkt
        | pkt.nipPlayerId >= 3 -> Left "player_id out of 3-player Co-op range (0..2)"
        | otherwise -> Right pkt

emptyRollbackState :: Word64 -> RollbackState
emptyRollbackState startTick = RollbackState startTick Map.empty 0 Nothing

ingestNetInput :: NetInputPacket -> RollbackState -> RollbackState
ingestNetInput pkt st =
  let late = pkt.nipTick < st.rbCurrentTick
      hist' = Map.insert (pkt.nipTick, pkt.nipPlayerId) pkt st.rbHistory
      rbTick =
        if late
          then Just (maybe pkt.nipTick (min pkt.nipTick) st.rbLastRollbackTick)
          else st.rbLastRollbackTick
   in st
        { rbHistory = hist'
        , rbRollbacksTriggered = st.rbRollbacksTriggered + if late then 1 else 0
        , rbLastRollbackTick = rbTick
        }

-- | Loopback UDP smoke test proving 3-player packet intake, late-tick rollback trigger, and upload rejection.
runUdpRollbackSmoke :: IO RollbackSmokeResult
runUdpRollbackSmoke =
  bracket
    (socket AF_INET Datagram 0)
    (\s -> close s `catch` (\(_ :: SomeException) -> pure ()))
    $ \srv -> do
      bind srv (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      port <- socketPort srv
      let dst = SockAddrInet port (tupleToHostAddress (127, 0, 0, 1))
      bracket
        (socket AF_INET Datagram 0)
        (\s -> close s `catch` (\(_ :: SomeException) -> pure ()))
        $ \cli -> do
          let p0 = NetInputPacket 120 0 1 1.0 0.0
              p1 = NetInputPacket 114 1 4 0.0 1.0 -- late packet -> triggers rollback to tick 114
              p2 = NetInputPacket 120 2 2 (-0.5) 0.5
          _ <- sendTo cli (BL.toStrict (encode p0)) dst
          _ <- sendTo cli (BL.toStrict (encode p1)) dst
          _ <- sendTo cli (BL.toStrict (encode p2)) dst
          r0 <- fst <$> recvFrom srv 1024
          r1 <- fst <$> recvFrom srv 1024
          r2 <- fst <$> recvFrom srv 1024
          let validPkts = [pkt | raw <- [r0, r1, r2], Right pkt <- [validateUploadPacket raw]]
              finalSt = foldr ingestNetInput (emptyRollbackState 120) (reverse validPkts)
              oversizeRej = case validateUploadPacket (BS.replicate 600 0x41) of Left _ -> True; Right _ -> False
              badPlayerRej =
                case validateUploadPacket (BL.toStrict (encode (NetInputPacket 120 9 0 0 0))) of
                  Left _ -> True
                  Right _ -> False
          pure $
            RollbackSmokeResult
              { rsrPacketsReceived = length validPkts
              , rsrRollbackTriggered = finalSt.rbRollbacksTriggered > 0
              , rsrRollbackTick = finalSt.rbLastRollbackTick
              , rsrUploadRejectedOversize = oversizeRej
              , rsrUploadRejectedInvalidPlayer = badPlayerRej
              }
