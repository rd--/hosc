{- | Base-level encode function for Osc packets (slow).
  For ordinary use see 'Sound.Osc.Coding.Encode.Builder'.
-}
module Sound.Osc.Coding.Encode.Base where

import qualified Data.Word {- base -}
import qualified Data.ByteString.Char8 as ByteString.Char8 {- bytestring -}
import qualified Data.ByteString.Lazy as ByteString.Lazy {- bytestring -}

import qualified Data.Binary {- binary -}

import Sound.Osc.Coding.Byte {- hosc -}
import Sound.Osc.Coding.Convert {- hosc -}
import Sound.Osc.Datum {- hosc -}
import Sound.Osc.Packet {- hosc -}
import Sound.Osc.Time {- hosc -}

-- | Align byte string, if required.
extend :: Data.Word.Word8 -> ByteString.Lazy.ByteString -> ByteString.Lazy.ByteString
extend p s = ByteString.Lazy.append s (ByteString.Lazy.replicate (align (ByteString.Lazy.length s)) p)

{- | Encode Osc 'Datum'.

MidiData: Bytes from MSB to LSB are: port id, status byte, data1, data2.

>>> encode_datum (blob [1, 2, 3, 4]) == ByteString.Lazy.pack [0, 0, 0, 4, 1, 2, 3, 4]
True

>>> encode_datum (Float 1) == ByteString.Lazy.pack [63, 128, 0, 0]
True

>>> encode_datum (Float 2) == ByteString.Lazy.pack [64, 0, 0, 0]
True

>>> encode_datum (Float 3) == ByteString.Lazy.pack [64, 64, 0, 0]
True

>>> encode_datum (Float 4) == ByteString.Lazy.pack [64, 128, 0, 0]
True

>>> encode_datum (Float 5) == ByteString.Lazy.pack [64, 160, 0, 0]
True

>>> encode_datum (Int32 65536) == ByteString.Lazy.pack [0, 1, 0, 0]
True

>>> encode_datum (Int32 (-65536)) == ByteString.Lazy.pack [255, 255, 0, 0]
True
-}
encode_datum :: Datum -> ByteString.Lazy.ByteString
encode_datum dt =
  case dt of
    Int32 i -> Data.Binary.encode i
    Int64 i -> Data.Binary.encode i
    Float f -> encode_f32 f
    Double d -> encode_f64 d
    TimeStamp t -> encode_word64 $ ntpr_to_ntpi t
    AsciiString s -> extend 0 (ByteString.Lazy.snoc (encode_ascii s) 0)
    Midi (MidiData b0 b1 b2 b3) -> ByteString.Lazy.pack [b0, b1, b2, b3]
    Blob b ->
      let n = Data.Binary.encode (int64_to_int32 (ByteString.Lazy.length b))
      in ByteString.Lazy.append n (extend 0 b)

{- | Encode Osc 'Message'.

>>> blob_unpack (encodeMessage (Message "/x" []))
[47,120,0,0,44,0,0,0]

>>> blob_unpack (encodeMessage (Message "/y" [float 3.141]))
[47,121,0,0,44,102,0,0,64,73,6,37]

>>> let m = Message "/n_set" [int32 (-1), string "freq", float 440, string "amp", float 0.1]
>>> let e = blob_unpack (encodeMessage m)
>>> length e
40

>>> take 20 e
[47,110,95,115,101,116,0,0,44,105,115,102,115,102,0,0,255,255,255,255]
-}
encodeMessage :: Message -> ByteString.Lazy.ByteString
encodeMessage (Message c l) =
  ByteString.Lazy.concat
    [ encode_datum (AsciiString (ByteString.Char8.pack c))
    , encode_datum (AsciiString (descriptor l))
    , ByteString.Lazy.concat (map encode_datum l)
    ]

-- | Encode Osc 'Message' as an Osc blob.
encode_message_blob :: Message -> Datum
encode_message_blob = Blob . encodeMessage

{- | Encode Osc 'Bundle'.

>>> blob_unpack (encodeBundle (Bundle immediately [Message "/x" []]))
[35,98,117,110,100,108,101,0,0,0,0,0,0,0,0,1,0,0,0,8,47,120,0,0,44,0,0,0]

>>> let m = Message "/n_set" [int32 (-1), string "freq", float 440, string "amp", float 0.1]
>>> let b = Bundle 0.0 [m]
>>> let e = blob_unpack (encodeBundle b)
>>> length e
60

>> take 20 e
[35,98,117,110,100,108,101,0,0,0,0,0,0,0,0,0,0,0,0,40]
-}
encodeBundle :: BundleOf Message -> ByteString.Lazy.ByteString
encodeBundle (Bundle t m) =
  ByteString.Lazy.concat
    [ bundleHeader
    , encode_word64 (ntpr_to_ntpi t)
    , ByteString.Lazy.concat (map (encode_datum . encode_message_blob) m)
    ]

-- | Encode Osc 'Packet'.
encodePacket :: PacketOf Message -> ByteString.Lazy.ByteString
encodePacket o =
  case o of
    Packet_Message m -> encodeMessage m
    Packet_Bundle b -> encodeBundle b
