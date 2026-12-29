-- | Network functions
module Sound.Osc.Transport.Network where

import qualified Control.Monad {- base -}
import qualified System.IO {- base -}

import qualified Data.ByteString as ByteString {- bytestring -}
import qualified Data.ByteString.Lazy as ByteString.Lazy {- bytestring -}

import qualified Network.Socket {- network -}
import qualified Network.Socket.ByteString {- network -}

--import qualified System.Network as Network {- network-light -}

-- * Socket

type Socket = Network.Socket.Socket
type SocketAddress = Network.Socket.SockAddr

-- | Convert 'Socket' to 'Handle'.
socket_to_handle :: Socket -> IO System.IO.Handle
socket_to_handle fd = Network.Socket.socketToHandle fd System.IO.ReadWriteMode

-- | Receive (strict)
socket_recv_data :: Socket -> IO ByteString.ByteString
socket_recv_data fd = Network.Socket.ByteString.recv fd 8192

-- | Receive (lazy)
socket_recv_data_lazy :: Socket -> IO ByteString.Lazy.LazyByteString
socket_recv_data_lazy fd = ByteString.Lazy.fromStrict <$> Network.Socket.ByteString.recv fd 8192

-- | Close socket.
socket_close :: Socket -> IO ()
socket_close = Network.Socket.close

-- | Send to specified address using 'Network.Socket.ByteString.sendAllTo.
socket_sendTo :: Socket -> ByteString.ByteString -> SocketAddress -> IO ()
socket_sendTo fd = Network.Socket.ByteString.sendAllTo fd

-- | Recv variant to collect message source address.
socket_recvFrom :: Socket -> IO (ByteString.ByteString, SocketAddress)
socket_recvFrom fd = Network.Socket.ByteString.recvFrom fd 8192

-- | Set option, ie. 'Network.Socket.Broadcast' or 'Network.Socket.RecvTimeOut'.
set_socket_opt :: Network.Socket.SocketOption -> Int -> Socket -> IO ()
set_socket_opt k v fd = Network.Socket.setSocketOption fd k v

-- | Get option.
get_socket_opt :: Network.Socket.SocketOption -> Socket -> IO Int
get_socket_opt k fd = Network.Socket.getSocketOption fd k

-- * Tcp

-- | Create and initialise Tcp socket.
tcp_socket :: (Socket -> SocketAddress -> IO ()) -> Maybe String -> Int -> IO Socket
tcp_socket f host port = do
  fd <- Network.Socket.socket Network.Socket.AF_INET Network.Socket.Stream 0
  let hints = Network.Socket.defaultHints {Network.Socket.addrFamily = Network.Socket.AF_INET} -- localhost=ipv4
  i : _ <- Network.Socket.getAddrInfo (Just hints) host (Just (show port))
  let sa = Network.Socket.addrAddress i
  _ <- f fd sa
  return fd

-- | Create and initialise Tcp handle.
tcp_handle :: (Socket -> SocketAddress -> IO ()) -> String -> Int -> IO System.IO.Handle
tcp_handle f host port = tcp_socket f (Just host) port >>= socket_to_handle

-- | Create connected Tcp handle.
tcp_connect :: String -> Int -> IO System.IO.Handle
tcp_connect h = tcp_handle Network.Socket.connect h

-- | 'Network.accept' connection at /s/ and run /f/.
tcp_server_f :: Socket -> (System.IO.Handle -> IO ()) -> IO ()
tcp_server_f s f = do
  (fd, _) <- Network.Socket.accept s
  h <- socket_to_handle fd
  f h

-- | A trivial 'Tcp' /Osc/ server.
tcp_server :: Int -> (System.IO.Handle -> IO ()) -> IO ()
tcp_server port f = do
  s <- tcp_socket Network.Socket.bind Nothing port
  Network.Socket.listen s 1
  let repeatM_ = sequence_ . repeat
  repeatM_ (tcp_server_f s f)

-- * Udp

-- | Create and initialise Udp socket.
udp_socket :: (Socket -> SocketAddress -> IO ()) -> String -> Int -> IO Socket
udp_socket f host port = do
  fd <- Network.Socket.socket Network.Socket.AF_INET Network.Socket.Datagram 0
  let hints = Network.Socket.defaultHints {Network.Socket.addrFamily = Network.Socket.AF_INET} -- localhost=ipv4
  i : _ <- Network.Socket.getAddrInfo (Just hints) (Just host) (Just (show port))
  let sa = Network.Socket.addrAddress i
  _ <- f fd sa
  return fd

-- | Create connected Tcp handle.
udp_connect :: String -> Int -> IO Socket
udp_connect fd = udp_socket Network.Socket.connect fd

-- | Send data over Udp using 'send'.
udp_send_data :: Socket -> ByteString.ByteString -> IO ()
udp_send_data fd d = do
  let l = ByteString.length d
  n <- Network.Socket.ByteString.send fd d
  Control.Monad.when (n /= l) (error (show ("udp_send_data", l, n)))

-- | Send data over Udp using 'sendAll'.
udp_sendAll_data :: Socket -> ByteString.ByteString -> IO ()
udp_sendAll_data fd = Network.Socket.ByteString.sendAll fd

-- | Trivial 'Udp' server socket.
udp_server :: String -> Int -> IO Socket
udp_server h = udp_socket Network.Socket.bind h

-- | Variant of 'udpServer' that doesn't require the host address.
udp_server' :: Int -> IO Socket
udp_server' p = do
  let hints =
        Network.Socket.defaultHints
          { Network.Socket.addrFamily = Network.Socket.AF_INET -- localhost=ipv4
          , Network.Socket.addrFlags = [Network.Socket.AI_PASSIVE, Network.Socket.AI_NUMERICSERV]
          , Network.Socket.addrSocketType = Network.Socket.Datagram
          }
  a : _ <- Network.Socket.getAddrInfo (Just hints) Nothing (Just (show p))
  s <- Network.Socket.socket (Network.Socket.addrFamily a) (Network.Socket.addrSocketType a) (Network.Socket.addrProtocol a)
  Network.Socket.setSocketOption s Network.Socket.ReuseAddr 1
  Network.Socket.bind s (Network.Socket.addrAddress a)
  return s
