-- | Optimised encode function for Osc packets.
module Sound.Osc.Coding.Encode.Builder (
  build_packet,
  encodeMessage,
  encodeBundle,
  encodePacket,
  encodePacket_strict,
) where

import qualified Data.Word {- base -}

import qualified Data.ByteString {- bytestring -}
import qualified Data.ByteString.Lazy {- bytestring -}

import qualified Blaze.ByteString.Builder {- blaze-builder -}
import qualified Blaze.ByteString.Builder.Char8 {- blaze-builder -}

import qualified Sound.Osc.Coding.Byte as Byte {- hosc -}
import qualified Sound.Osc.Coding.Cast as Cast {- hosc -}
import qualified Sound.Osc.Coding.Convert as Convert {- hosc -}
import Sound.Osc.Datum {- hosc -}
import Sound.Osc.Packet {- hosc -}
import qualified Sound.Osc.Time as Time {- hosc -}

-- | Generate a list of zero bytes for padding.
padding :: Int -> [Data.Word.Word8]
padding n = replicate n 0

-- | Nul byte (0) and then zero padding.
nul_and_padding :: Int -> Blaze.ByteString.Builder.Builder
nul_and_padding n = Blaze.ByteString.Builder.fromWord8s (0 : padding (Byte.align n))

-- | Encode a string with zero padding.
build_ascii :: Ascii -> Blaze.ByteString.Builder.Builder
build_ascii s = Blaze.ByteString.Builder.fromByteString s <> nul_and_padding (Data.ByteString.length s + 1)

-- | Encode a string with zero padding.
build_string :: String -> Blaze.ByteString.Builder.Builder
build_string s = Blaze.ByteString.Builder.Char8.fromString s <> nul_and_padding (length s + 1)

-- | Encode a byte string with prepended length and zero padding.
build_bytes :: Data.ByteString.Lazy.ByteString -> Blaze.ByteString.Builder.Builder
build_bytes s =
  Blaze.ByteString.Builder.fromInt32be (Convert.int64_to_int32 (Data.ByteString.Lazy.length s))
    <> Blaze.ByteString.Builder.fromLazyByteString s
    <> Blaze.ByteString.Builder.fromWord8s (padding (Convert.int64_to_int (Byte.align (Data.ByteString.Lazy.length s))))

-- | Encode an Osc datum.
build_datum :: Datum -> Blaze.ByteString.Builder.Builder
build_datum d =
  case d of
    Int32 i -> Blaze.ByteString.Builder.fromInt32be i
    Int64 i -> Blaze.ByteString.Builder.fromInt64be i
    Float n -> Blaze.ByteString.Builder.fromWord32be (Cast.f32_w32 n)
    Double n -> Blaze.ByteString.Builder.fromWord64be (Cast.f64_w64 n)
    TimeStamp t -> Blaze.ByteString.Builder.fromWord64be (Time.ntpr_to_ntpi t)
    AsciiString s -> build_ascii s
    Midi (MidiData b0 b1 b2 b3) -> Blaze.ByteString.Builder.fromWord8s [b0, b1, b2, b3]
    Blob b -> build_bytes b

-- | Encode an Osc 'Message'.
build_message :: Message -> Blaze.ByteString.Builder.Builder
build_message (Message c l) =
  mconcat
    [ build_string c
    , build_ascii (descriptor l)
    , mconcat (map build_datum l)
    ]

-- | Encode an Osc 'Bundle'.
build_bundle_ntpi :: Time.Ntp64 -> [Message] -> Blaze.ByteString.Builder.Builder
build_bundle_ntpi t l =
  mconcat
    [ Blaze.ByteString.Builder.fromLazyByteString Byte.bundleHeader
    , Blaze.ByteString.Builder.fromWord64be t
    , mconcat (map (build_bytes . Blaze.ByteString.Builder.toLazyByteString . build_message) l)
    ]

-- | Builder for an Osc 'Packet'.
build_packet :: PacketOf Message -> Blaze.ByteString.Builder.Builder
build_packet o =
  case o of
    Packet_Message m -> build_message m
    Packet_Bundle (Bundle t m) -> build_bundle_ntpi (Time.ntpr_to_ntpi t) m

{-# INLINE encodePacket #-}
{-# INLINE encodeMessage #-}
{-# INLINE encodeBundle #-}
{-# INLINE encodePacket_strict #-}

-- | Encode an Osc 'Packet'.
encodePacket :: PacketOf Message -> Data.ByteString.Lazy.ByteString
encodePacket = Blaze.ByteString.Builder.toLazyByteString . build_packet

{- | Encode an Osc 'Message', ie. 'encodePacket' of 'Packet_Message'.

>>> let m = [47,103,95,102,114,101,101,0,44,105,0,0,0,0,0,0]
>>> encodeMessage (Message "/g_free" [Int32 0]) == Data.ByteString.Lazy.pack m
True
-}
encodeMessage :: Message -> Data.ByteString.Lazy.ByteString
encodeMessage = encodePacket . Packet_Message

{- | Encode an Osc 'Bundle', ie. 'encodePacket' of 'Packet_Bundle'.

>>> let m = [47,103,95,102,114,101,101,0,44,105,0,0,0,0,0,0]
>>> let b = [35,98,117,110,100,108,101,0,0,0,0,0,0,0,0,1,0,0,0,16] ++ m
>>> encodeBundle (Bundle immediately [Message "/g_free" [Int32 0]]) == Data.ByteString.Lazy.pack b
True
-}
encodeBundle :: BundleOf Message -> Data.ByteString.Lazy.ByteString
encodeBundle = encodePacket . Packet_Bundle

-- | Encode an Osc 'Packet' to a strict 'Data.ByteString.ByteString'.
encodePacket_strict :: PacketOf Message -> Data.ByteString.ByteString
encodePacket_strict = Blaze.ByteString.Builder.toByteString . build_packet
