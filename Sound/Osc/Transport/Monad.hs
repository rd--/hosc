-- | Monad class implementing an Open Sound Control transport.
module Sound.Osc.Transport.Monad where

import qualified Control.Monad {- base -}
import qualified Control.Monad.IO.Class {- base -}
import qualified Data.List {- base -}
import qualified Data.Maybe {- base -}

import qualified Control.Monad.Trans.Reader {- transformers -}

import qualified Sound.Osc.Datum as Datum {- hosc -}
import qualified Sound.Osc.Packet as Packet {- hosc -}
import qualified Sound.Osc.Transport.Fd as Fd {- hosc -}
import qualified Sound.Osc.Wait as Wait {- hosc -}

-- | Sender monad.
class Monad m => SendOsc m where
  -- | Encode and send an Osc packet.
  sendPacket :: Packet.PacketOf Packet.Message -> m ()

-- | Receiver monad.
class Monad m => RecvOsc m where
  -- | Receive and decode an Osc packet.
  recvPacket :: m (Packet.PacketOf Packet.Message)

-- | 'DuplexOsc' is the union of 'SendOsc' and 'RecvOsc'.
class (SendOsc m, RecvOsc m) => DuplexOsc m

-- | 'Transport' is 'DuplexOsc' with a 'MonadIO' constraint.
class (DuplexOsc m, Control.Monad.IO.Class.MonadIO m) => Transport m

-- | 'SendOsc' over 'ReaderT'.
instance (Fd.Transport t, Control.Monad.IO.Class.MonadIO io) => SendOsc (Control.Monad.Trans.Reader.ReaderT t io) where
  sendPacket p = Control.Monad.Trans.Reader.ReaderT (Control.Monad.IO.Class.liftIO . flip Fd.sendPacket p)

-- | 'RecvOsc' over 'ReaderT'.
instance (Fd.Transport t, Control.Monad.IO.Class.MonadIO io) => RecvOsc (Control.Monad.Trans.Reader.ReaderT t io) where
  recvPacket = Control.Monad.Trans.Reader.ReaderT (Control.Monad.IO.Class.liftIO . Fd.recvPacket)

-- | 'DuplexOsc' over 'ReaderT'.
instance (Fd.Transport t, Control.Monad.IO.Class.MonadIO io) => DuplexOsc (Control.Monad.Trans.Reader.ReaderT t io)

-- | 'Transport' over 'ReaderT'.
instance (Fd.Transport t, Control.Monad.IO.Class.MonadIO io) => Transport (Control.Monad.Trans.Reader.ReaderT t io)

-- | Transport connection.
type Connection t a = Control.Monad.Trans.Reader.ReaderT t IO a

-- | Bracket Open Sound Control communication.
withTransport :: Fd.Transport t => IO t -> Connection t r -> IO r
withTransport u = Fd.withTransport u . Control.Monad.Trans.Reader.runReaderT

-- | 'void' of 'withTransport'.
withTransport_ :: Fd.Transport t => IO t -> Connection t r -> IO ()
withTransport_ u = Control.Monad.void . withTransport u

-- * Send

-- | Type restricted synonym for 'sendOsc'.
sendMessage :: SendOsc m => Packet.Message -> m ()
sendMessage = sendPacket . Packet.Packet_Message

-- | Type restricted synonym for 'sendOsc'.
sendBundle :: SendOsc m => Packet.BundleOf Packet.Message -> m ()
sendBundle = sendPacket . Packet.Packet_Bundle

-- * Receive

-- | Variant of 'recvPacket' that runs 'packet_to_bundle'.
recvBundle :: (RecvOsc m) => m (Packet.BundleOf Packet.Message)
recvBundle = fmap Packet.packet_to_bundle recvPacket

-- | Variant of 'recvPacket' that runs 'packet_to_message'.
recvMessage :: (RecvOsc m) => m (Maybe Packet.Message)
recvMessage = fmap Packet.packet_to_message recvPacket

-- | Erroring variant.
recvMessage_err :: RecvOsc m => m Packet.Message
recvMessage_err = fmap (Data.Maybe.fromMaybe (error "recvMessage")) recvMessage

-- | Variant of 'recvPacket' that runs 'packetMessages'.
recvMessages :: (RecvOsc m) => m [Packet.Message]
recvMessages = fmap Packet.packetMessages recvPacket

-- * Wait

{- | Wait until a 'Packet' arrives for which the supplied predicate answers 'True',
discarding intervening packets.
-}
waitUntil :: (RecvOsc m) => (Packet.PacketOf Packet.Message -> Bool) -> m (Packet.PacketOf Packet.Message)
waitUntil f = Wait.whileFalse f recvPacket

{- | Wait until a 'Packet' arrives where the supplied function does not answer 'Nothing',
discarding intervening packets.
-}
waitFor :: (RecvOsc m) => (Packet.PacketOf Packet.Message -> Maybe a) -> m a
waitFor f = Wait.whileNothing f recvPacket

-- | 'waitUntil' 'packet_is_immediate'.
waitImmediate :: RecvOsc m => m (Packet.PacketOf Packet.Message)
waitImmediate = waitUntil Packet.packet_is_immediate

{- | 'waitFor' 'packet_to_message',
ie. an incoming 'Message' or immediate mode 'Bundle' with one element.
-}
waitMessage :: RecvOsc m => m Packet.Message
waitMessage = waitFor Packet.packet_to_message

{- | A 'waitFor' for variant using 'packet_has_address' to match on
the 'Address_Pattern' of incoming 'Packets'.
-}
waitAddress :: RecvOsc m => Packet.Address_Pattern -> m (Packet.PacketOf Packet.Message)
waitAddress s =
  let f o = if Packet.packet_has_address s o then Just o else Nothing
  in waitFor f

-- | Variant on 'waitAddress' that returns matching 'Message'.
waitReply :: RecvOsc m => Packet.Address_Pattern -> m Packet.Message
waitReply s =
  let f =
        Data.Maybe.fromMaybe (error "waitReply: message not located?")
          . Data.List.find (Packet.message_has_address s)
          . Packet.packetMessages
  in fmap f (waitAddress s)

-- | Variant of 'waitReply' that runs 'messageDatum'.
waitDatum :: RecvOsc m => Packet.Address_Pattern -> m [Datum.Datum]
waitDatum = fmap Packet.messageDatum . waitReply
