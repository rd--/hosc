{- | Base-level decode function for Osc packets.
  For ordinary use see 'Sound.Osc.Coding.Decode.Binary'.
-}
module Sound.Osc.Coding.Decode.Base (
  decodeMessage,
  decodeBundle,
  decodePacket,
) where

import qualified Data.List {- base -}
import qualified Data.Maybe {- base -}

import qualified Data.Binary {- binary -}
import qualified Data.ByteString.Char8 as ByteString.Char8 {- bytestring -}
import qualified Data.ByteString.Lazy as ByteString.Lazy {- bytestring -}

import Sound.Osc.Coding.Byte {- hosc -}
import Sound.Osc.Coding.Convert {- hosc -}
import Sound.Osc.Datum {- hosc -}
import Sound.Osc.Packet {- hosc -}
import qualified Sound.Osc.Time {- hosc -}

-- | The plain byte count of an Osc value.
size :: DatumType -> ByteString.Lazy.ByteString -> Int
size ty b =
  case ty of
    'i' -> 4 -- Int32
    'f' -> 4 -- Float
    'd' -> 8 -- Double
    't' -> 8 -- Time (NTP)
    'm' -> 4 -- MIDI
    's' ->
      int64_to_int
        ( Data.Maybe.fromMaybe
            (error ("size: no terminating zero: " ++ show b))
            (ByteString.Lazy.elemIndex 0 b)
        )
    'b' -> decode_i32 (ByteString.Lazy.take 4 b)
    _ -> error "size: illegal type"

-- | The storage byte count (aligned) of an Osc value.
storage :: DatumType -> ByteString.Lazy.ByteString -> Int
storage ty b =
  case ty of
    's' -> let n = size 's' b + 1 in n + align n
    'b' -> let n = size 'b' b in n + align n + 4
    _ -> size ty ByteString.Lazy.empty

-- | Decode an Osc datum
decode_datum :: DatumType -> ByteString.Lazy.ByteString -> Datum
decode_datum ty b =
  case ty of
    'i' -> Int32 (Data.Binary.decode b)
    'h' -> Int64 (Data.Binary.decode b)
    'f' -> Float (decode_f32 b)
    'd' -> Double (decode_f64 b)
    's' -> AsciiString (decode_ascii (b_take (size 's' b) b))
    'b' -> Blob (b_take (size 'b' b) (ByteString.Lazy.drop 4 b))
    't' -> TimeStamp (Sound.Osc.Time.ntpi_to_ntpr (decode_word64 b))
    'm' ->
      case ByteString.Lazy.unpack (ByteString.Lazy.take 4 b) of
        [b0, b1, b2, b3] -> midi (b0, b1, b2, b3)
        _ -> error "decode_datum: illegal midi data"
    _ -> error ("decode_datum: illegal type (" ++ [ty] ++ ")")

-- | Decode a sequence of Osc datum given a type descriptor string.
decode_datum_seq :: Ascii -> ByteString.Lazy.ByteString -> [Datum]
decode_datum_seq cs b =
  let swap (x, y) = (y, x)
      cs' = ByteString.Char8.unpack cs
      f b' c = swap (ByteString.Lazy.splitAt (int_to_int64 (storage c b')) b')
  in zipWith decode_datum cs' (snd (Data.List.mapAccumL f b cs'))

-- | Decode an Osc 'Message'.
decodeMessage :: ByteString.Lazy.ByteString -> Message
decodeMessage b =
  let n = storage 's' b
      cmd = decode_datum 's' b
      m = storage 's' (b_drop n b)
  in case (cmd, decode_datum 's' (b_drop n b)) of
      (AsciiString cmd', AsciiString dsc) ->
        let arg = decode_datum_seq (descriptor_tags dsc) (b_drop (n + m) b)
        in Message (ByteString.Char8.unpack cmd') arg
      _ -> error "decodeMessage"

-- | Decode a sequence of length prefixed (Int32) Osc messages.
decode_message_seq :: ByteString.Lazy.ByteString -> [Message]
decode_message_seq b =
  let s = decode_i32 b
      m = decodeMessage (b_drop 4 b)
      nxt = decode_message_seq (b_drop (4 + s) b)
  in if ByteString.Lazy.length b == 0 then [] else m : nxt

-- | Decode an Osc 'Bundle'.
decodeBundle :: ByteString.Lazy.ByteString -> BundleOf Message
decodeBundle b =
  let h = storage 's' b -- header (should be '#bundle')
      t = storage 't' (b_drop h b) -- time
  in case decode_datum 't' (b_drop h b) of
      TimeStamp timeStamp -> Bundle timeStamp (decode_message_seq (b_drop (h + t) b))
      _ -> error "decodeBundle"

{- | Decode an Osc 'Packet'.

>>> let b = ByteString.Lazy.pack [47,103,95,102,114,101,101,0,44,105,0,0,0,0,0,0]
>>> decodePacket b == Packet_Message (Message "/g_free" [Int32 0])
True
-}
decodePacket :: ByteString.Lazy.ByteString -> PacketOf Message
decodePacket b =
  if bundleHeader `ByteString.Lazy.isPrefixOf` b
    then Packet_Bundle (decodeBundle b)
    else Packet_Message (decodeMessage b)

-- * Util

-- | 'ByteString.Lazy.take' with 'Int' count.
b_take :: Int -> ByteString.Lazy.ByteString -> ByteString.Lazy.ByteString
b_take = ByteString.Lazy.take . int_to_int64

-- | 'ByteString.Lazy.drop' with 'Int' count.
b_drop :: Int -> ByteString.Lazy.ByteString -> ByteString.Lazy.ByteString
b_drop = ByteString.Lazy.drop . int_to_int64
