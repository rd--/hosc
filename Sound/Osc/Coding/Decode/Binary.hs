-- | Optimised decode function for Osc packets.
module Sound.Osc.Coding.Decode.Binary (
  get_packet,
  decodeMessage,
  decodeBundle,
  decodePacket,
  decodePacket_strict,
  decodeMessageOr,
  decodeBundleOr,
  decodePacketOr,
) where

import qualified Control.Applicative {- base -}
import qualified Control.Monad {- base -}
import qualified Data.Word {- base -}

import qualified Data.Binary.Get {- binary -}

import qualified Data.ByteString.Char8 as ByteString.Char8 {- bytestring -}
import qualified Data.ByteString.Lazy as ByteString.Lazy {- bytestring -}
import qualified Data.ByteString.Lazy.Char8 as ByteString.Lazy.Char8 {- bytestring -}

import qualified Sound.Osc.Coding.Byte as Byte {- hosc -}
import qualified Sound.Osc.Coding.Convert as Convert {- hosc -}
import qualified Sound.Osc.Datum as Datum {- hosc -}
import qualified Sound.Osc.Packet as Packet {- hosc -}
import qualified Sound.Osc.Time as Time {- hosc -}

-- | Get an aligned Osc string.
get_string :: Data.Binary.Get.Get String
get_string = do
  s <- Data.Binary.Get.getLazyByteStringNul
  Data.Binary.Get.skip (Convert.int64_to_int (Byte.align (ByteString.Lazy.length s + 1)))
  return (ByteString.Lazy.Char8.unpack s)

-- | Get an aligned Osc string.
get_ascii :: Data.Binary.Get.Get Datum.Ascii
get_ascii = do
  s <- Data.Binary.Get.getLazyByteStringNul
  Data.Binary.Get.skip (Convert.int64_to_int (Byte.align (ByteString.Lazy.length s + 1)))
  return (ByteString.Char8.pack (ByteString.Lazy.Char8.unpack s))

-- | Get binary data prefixed by byte count.
get_bytes :: Data.Word.Word32 -> Data.Binary.Get.Get ByteString.Lazy.ByteString
get_bytes n = do
  b <- Data.Binary.Get.getLazyByteString (Convert.word32_to_int64 n)
  if n /= Convert.int64_to_word32 (ByteString.Lazy.length b)
    then fail "get_bytes: end of stream"
    else Data.Binary.Get.skip (Convert.word32_to_int (Byte.align n))
  return b

-- | Get an Osc datum.
get_datum :: Datum.DatumType -> Data.Binary.Get.Get Datum.Datum
get_datum ty =
  case ty of
    'i' -> fmap Datum.Int32 Data.Binary.Get.getInt32be
    'h' -> fmap Datum.Int64 Data.Binary.Get.getInt64be
    'f' -> fmap Datum.Float Data.Binary.Get.getFloatbe
    'd' -> fmap Datum.Double Data.Binary.Get.getDoublebe
    's' -> fmap Datum.AsciiString get_ascii
    'b' -> fmap Datum.Blob (get_bytes =<< Data.Binary.Get.getWord32be)
    't' -> fmap (Datum.TimeStamp . Time.ntpi_to_ntpr) Data.Binary.Get.getWord64be
    'm' -> fmap Datum.Midi ( Control.Monad.liftM4
                             Datum.MidiData
                             Data.Binary.Get.getWord8
                             Data.Binary.Get.getWord8
                             Data.Binary.Get.getWord8
                             Data.Binary.Get.getWord8 )
    _ -> fail ("get_datum: illegal type " ++ show ty)

-- | Get an Osc 'Message', fail if type descriptor is invalid.
get_message :: Data.Binary.Get.Get Packet.Message
get_message = do
  cmd <- get_string
  dsc <- get_ascii
  case ByteString.Char8.unpack dsc of
    ',' : tags -> do
      arg <- mapM get_datum tags
      return (Packet.Message cmd arg)
    e -> fail ("get_message: invalid type descriptor string: " ++ e)

-- | Get a sequence of Osc 'Message's, each one headed by its length.
get_message_seq :: Data.Binary.Get.Get [Packet.Message]
get_message_seq = do
  b <- Data.Binary.Get.isEmpty
  if b
    then return []
    else do
      p <- flip Data.Binary.Get.isolate get_message . Convert.word32_to_int =<< Data.Binary.Get.getWord32be
      ps <- get_message_seq
      return (p : ps)

-- | Get a bundle. Fail if bundle header is not found in packet.
get_bundle :: Data.Binary.Get.Get (Packet.BundleOf Packet.Message)
get_bundle = do
  h <- Data.Binary.Get.getByteString (ByteString.Char8.length Byte.bundleHeader_strict)
  Control.Monad.when (h /= Byte.bundleHeader_strict) (fail "get_bundle: not a bundle")
  t <- fmap Time.ntpi_to_ntpr Data.Binary.Get.getWord64be
  fmap (Packet.Bundle t) get_message_seq

-- | Get an Osc 'Packet'.
get_packet :: Data.Binary.Get.Get (Packet.PacketOf Packet.Message)
get_packet =
  fmap Packet.Packet_Bundle get_bundle
  Control.Applicative.<|>
  fmap Packet.Packet_Message get_message

{-# INLINE decodeMessage #-}
{-# INLINE decodeBundle #-}
{-# INLINE decodePacket #-}
{-# INLINE decodePacket_strict #-}

{- | Decode an Osc 'Message' from a lazy ByteString.

>>> let b = ByteString.Lazy.pack [47,103,95,102,114,101,101,0,44,105,0,0,0,0,0,0]
>>> decodeMessage b == Packet.Message "/g_free" [Datum.Int32 0]
True
-}
decodeMessage :: ByteString.Lazy.ByteString -> Packet.Message
decodeMessage = Data.Binary.Get.runGet get_message

-- | Decode an Osc 'Bundle' from a lazy ByteString.
decodeBundle :: ByteString.Lazy.ByteString -> Packet.BundleOf Packet.Message
decodeBundle = Data.Binary.Get.runGet get_bundle

-- | Run decoder and report any error.
runDecoder :: Data.Binary.Get.Get t -> ByteString.Lazy.Char8.ByteString -> Either String t
runDecoder f p =
  case Data.Binary.Get.runGetOrFail f p of
    Left (_, _, err) -> Left err
    Right (_, _, decoded) -> Right decoded

{- | Decode an Osc packet from a lazy ByteString.

>>> let b = ByteString.Lazy.pack [47,103,95,102,114,101,101,0,44,105,0,0,0,0,0,0]
>>> decodePacket b == Packet.Packet_Message (Packet.Message "/g_free" [Datum.Int32 0])
True
-}
decodePacket :: ByteString.Lazy.ByteString -> Packet.PacketOf Packet.Message
decodePacket = Data.Binary.Get.runGet get_packet

-- | Decode an Osc packet from a strict Char8 ByteString.
decodePacket_strict :: ByteString.Char8.ByteString -> Packet.PacketOf Packet.Message
decodePacket_strict = Data.Binary.Get.runGet get_packet . ByteString.Lazy.fromChunks . (: [])

{- | Either decode Osc message or return an error message.
Prevents application halt for non-valid message/bundle/packet arrives.

>>> let b = ByteString.Lazy.pack [1,2,3,2,1]
>>> decodePacketOr b
Left "not enough bytes"
-}
decodeMessageOr :: ByteString.Lazy.ByteString -> Either String Packet.Message
decodeMessageOr = runDecoder get_message

decodeBundleOr :: ByteString.Lazy.ByteString -> Either String Packet.Bundle
decodeBundleOr = runDecoder get_bundle

decodePacketOr :: ByteString.Lazy.ByteString -> Either String Packet.Packet
decodePacketOr = runDecoder get_packet
