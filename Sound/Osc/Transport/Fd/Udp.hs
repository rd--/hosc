-- | Osc over Udp implementation.
module Sound.Osc.Transport.Fd.Udp where

import qualified Control.Exception {- base -}
import qualified Data.Bifunctor {- base -}

import qualified Sound.Osc.Coding.Decode.Binary as Binary {- hosc -}
import qualified Sound.Osc.Coding.Encode.Builder as Builder {- hosc -}
import qualified Sound.Osc.Packet as Packet {- hosc -}
import qualified Sound.Osc.Transport.Fd as Fd {- hosc -}
import qualified Sound.Osc.Transport.Network as Network {- hosc -}

-- | The Udp transport handle data type.
newtype Udp = Udp {udpSocket :: Network.Socket}

-- | Send packet over Udp.
udp_send_packet :: Udp -> Packet.PacketOf Packet.Message -> IO ()
udp_send_packet (Udp fd) = Network.udp_sendAll_data fd . Builder.encodePacket_strict

-- | Receive packet over Udp.
udp_recv_packet :: Udp -> IO (Packet.PacketOf Packet.Message)
udp_recv_packet (Udp fd) = fmap Binary.decodePacket_strict (Network.socket_recv_data fd)

udp_recv_packet_or :: Udp -> IO (Either String Packet.Packet)
udp_recv_packet_or (Udp fd) = fmap Binary.decodePacketOr (Network.socket_recv_data_lazy fd)

-- | Close Udp.
udp_close :: Udp -> IO ()
udp_close (Udp fd) = Network.socket_close fd

-- | 'Udp' is an instance of 'Fd.Transport'.
instance Fd.Transport Udp where
  sendPacket = udp_send_packet
  recvPacket = udp_recv_packet
  recvPacketOr = udp_recv_packet_or
  close = udp_close

-- | Bracket Udp communication.
with_udp :: IO Udp -> (Udp -> IO t) -> IO t
with_udp u = Control.Exception.bracket u udp_close

-- | Make a 'Udp' connection.
openUdp :: String -> Int -> IO Udp
openUdp h = fmap Udp . Network.udp_connect h

{- | Trivial 'Udp' server socket.

> import Control.Concurrent
> import Control.Monad

> let u0 = udpServer "127.0.0.1" 57300
> t0 <- forkIO (Fd.withTransport u0 (\fd -> forever (Fd.recvMessage fd >>= print >> print "Received message, continuing")))
> killThread t0

> let u1 = openUdp "127.0.0.1" 57300
> Fd.withTransport u1 (\fd -> Fd.sendMessage fd (Packet.message "/n" []))
-}
udpServer :: String -> Int -> IO Udp
udpServer h = fmap Udp . Network.udp_server h

-- | Variant of 'udpServer' that doesn't require the host address.
udp_server :: Int -> IO Udp
udp_server = fmap Udp . Network.udp_server'

-- | Send to specified address using 'Network.Socket.ByteString.sendAllTo.
sendTo :: Udp -> Packet.PacketOf Packet.Message -> Network.SocketAddress -> IO ()
sendTo (Udp fd) p = Network.socket_sendTo fd (Builder.encodePacket_strict p)

-- | Recv variant to collect message source address.
recvFrom :: Udp -> IO (Packet.PacketOf Packet.Message, Network.SocketAddress)
recvFrom (Udp fd) = fmap (Data.Bifunctor.first Binary.decodePacket_strict) (Network.socket_recvFrom fd)
