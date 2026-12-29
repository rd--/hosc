{- | Byte-level coding utility functions.
Plain forms are big-endian, little-endian forms have @_le@ suffix.
-}
module Sound.Osc.Coding.Byte where

import qualified Data.Bits {- base -}
import qualified Data.Int {- base -}
import qualified Data.Word {- base -}
import qualified System.IO {- base -}

import qualified GHC.ByteOrder {- base -}

import qualified Data.Binary as Binary {- binary -}
import qualified Data.Binary.Get as Binary.Get {- binary -}
import qualified Data.Binary.Put as Binary.Put {- binary -}

import qualified Data.ByteString as ByteString {- bytestring -}
import qualified Data.ByteString.Char8 as ByteString.Char8 {- bytestring -}
import qualified Data.ByteString.Internal as ByteString.Internal {- bytestring -}
import qualified Data.ByteString.Lazy as ByteString.Lazy {- bytestring -}
import qualified Data.ByteString.Lazy.Char8 as ByteString.Lazy.Char8 {- bytestring -}
import qualified Data.ByteString.Unsafe as ByteString.Unsafe {- bytestring -}

import qualified Sound.Osc.Coding.Convert as Convert {- hosc -}

-- * Encode

-- | Type specialised 'Binary.encode' (big-endian).
encode_int8 :: Data.Int.Int8 -> ByteString.Lazy.ByteString
encode_int8 = Binary.encode

{- | Type specialised 'Binary.encode' (big-endian).

>>> encode_int16 0x0102
"\SOH\STX"

>>> ByteString.Lazy.pack [0x01,0x02]
"\SOH\STX"
-}
encode_int16 :: Data.Int.Int16 -> ByteString.Lazy.ByteString
encode_int16 = Binary.encode

{- | Little-endian.

>>> encode_int16_le 0x0102 == ByteString.Lazy.pack [0x02,0x01]
True
-}
encode_int16_le :: Data.Int.Int16 -> ByteString.Lazy.ByteString
encode_int16_le = Binary.Put.runPut . Binary.Put.putInt16le

-- | Encode a signed 64-bit integer (big-endian).
encode_int64 :: Data.Int.Int64 -> ByteString.Lazy.ByteString
encode_int64 = Binary.encode

-- | Type specialised 'Binary.encode' (big-endian).
encode_word8 :: Data.Word.Word8 -> ByteString.Lazy.ByteString
encode_word8 = Binary.encode

{- | Type specialised 'Binary.encode' (big-endian).

>>> encode_word16 0x0102 == ByteString.Lazy.pack [0x01,0x02]
True
-}
encode_word16 :: Data.Word.Word16 -> ByteString.Lazy.ByteString
encode_word16 = Binary.encode

{- | Little-endian.

>>> encode_word16_le 0x0102 == ByteString.Lazy.pack [0x02,0x01]
True
-}
encode_word16_le :: Data.Word.Word16 -> ByteString.Lazy.ByteString
encode_word16_le = Binary.Put.runPut . Binary.Put.putWord16le

-- | Type specialised 'Binary.encode'.
encode_word32 :: Data.Word.Word32 -> ByteString.Lazy.ByteString
encode_word32 = Binary.encode

-- | Little-endian variant of 'encode_word32'.
encode_word32_le :: Data.Word.Word32 -> ByteString.Lazy.ByteString
encode_word32_le = Binary.Put.runPut . Binary.Put.putWord32le

-- | Encode an unsigned 64-bit integer.
encode_word64 :: Data.Word.Word64 -> ByteString.Lazy.ByteString
encode_word64 = Binary.encode

-- * Encode/Int

-- | Encode a signed 8-bit integer.
encode_i8 :: Int -> ByteString.Lazy.ByteString
encode_i8 = encode_int8 . Convert.int_to_int8

-- | Encode an un-signed 8-bit integer.
encode_u8 :: Int -> ByteString.Lazy.ByteString
encode_u8 = encode_word8 . Convert.int_to_word8

{- | Encode an un-signed 16-bit integer.

>>> encode_u16 0x0102 == ByteString.Lazy.pack [1,2]
True
-}
encode_u16 :: Int -> ByteString.Lazy.ByteString
encode_u16 = encode_word16 . Convert.int_to_word16

{- | Little-endian.

>>> encode_u16_le 0x0102 == ByteString.Lazy.pack [2,1]
True
-}
encode_u16_le :: Int -> ByteString.Lazy.ByteString
encode_u16_le = encode_word16_le . Convert.int_to_word16

-- | Encode a signed 16-bit integer.
encode_i16 :: Int -> ByteString.Lazy.ByteString
encode_i16 = Binary.encode . Convert.int_to_int16

-- | Encode a signed 32-bit integer.
encode_i32 :: Int -> ByteString.Lazy.ByteString
encode_i32 = Binary.encode . Convert.int_to_int32

{- | Encode an unsigned 32-bit integer.

>>> ByteString.Lazy.unpack (encode_u32 0x01020304)
[1,2,3,4]
-}
encode_u32 :: Int -> ByteString.Lazy.ByteString
encode_u32 = encode_word32 . Convert.int_to_word32

{- | Little-endian.

>>> ByteString.Lazy.unpack (encode_u32_le 0x01020304)
[4,3,2,1]
-}
encode_u32_le :: Int -> ByteString.Lazy.ByteString
encode_u32_le = encode_word32_le . Convert.int_to_word32

-- * Encode/Float

{- | Encode a 32-bit IEEE floating point number.

>>> ByteString.Lazy.unpack (encode_f32 3.141)
[64,73,6,37]
-}
encode_f32 :: Float -> ByteString.Lazy.ByteString
encode_f32 = Binary.Put.runPut . Binary.Put.putFloatbe

{- | Little-endian variant of 'encode_f32'.

>>> ByteString.Lazy.unpack (encode_f32_le 3.141)
[37,6,73,64]
-}
encode_f32_le :: Float -> ByteString.Lazy.ByteString
encode_f32_le = Binary.Put.runPut . Binary.Put.putFloatle

{- | Encode a 64-bit IEEE floating point number.

>>> ByteString.Lazy.unpack (encode_f64 3.141)
[64,9,32,196,155,165,227,84]
-}
encode_f64 :: Double -> ByteString.Lazy.ByteString
encode_f64 = Binary.Put.runPut . Binary.Put.putDoublebe

{- | Little-endian variant of 'encode_f64'.

>>> ByteString.Lazy.unpack (encode_f64_le 3.141)
[84,227,165,155,196,32,9,64]
-}
encode_f64_le :: Double -> ByteString.Lazy.ByteString
encode_f64_le = Binary.Put.runPut . Binary.Put.putDoublele

-- * Encode/Ascii

-- | Encode an Ascii string (Ascii at Datum is an alias for a Char8 Bytetring).
encode_ascii :: ByteString.Char8.ByteString -> ByteString.Lazy.ByteString
encode_ascii = ByteString.Lazy.pack . ByteString.unpack

-- * Decode

-- | Type specialised 'Binary.decode'.
decode_word16 :: ByteString.Lazy.ByteString -> Data.Word.Word16
decode_word16 = Binary.decode

-- | Little-endian variant of 'decode_word16'.
decode_word16_le :: ByteString.Lazy.ByteString -> Data.Word.Word16
decode_word16_le = Binary.Get.runGet Binary.Get.getWord16le

-- | Type specialised 'Binary.decode'.
decode_int16 :: ByteString.Lazy.ByteString -> Data.Int.Int16
decode_int16 = Binary.decode

-- | Type specialised 'Binary.decode'.
decode_word32 :: ByteString.Lazy.ByteString -> Data.Word.Word32
decode_word32 = Binary.decode

-- | Little-endian variant of 'decode_word32'.
decode_word32_le :: ByteString.Lazy.ByteString -> Data.Word.Word32
decode_word32_le = Binary.Get.runGet Binary.Get.getWord32le

-- | Type specialised 'Binary.decode'.
decode_int64 :: ByteString.Lazy.ByteString -> Data.Int.Int64
decode_int64 = Binary.decode

-- | Type specialised 'Binary.decode'.
decode_word64 :: ByteString.Lazy.ByteString -> Data.Word.Word64
decode_word64 = Binary.decode

-- * Decode/Int

-- | Decode an un-signed 8-bit integer.
decode_u8 :: ByteString.Lazy.ByteString -> Int
decode_u8 = Convert.word8_to_int . ByteString.Lazy.head

-- | Decode a signed 8-bit integer.
decode_i8 :: ByteString.Lazy.ByteString -> Int
decode_i8 = Convert.int8_to_int . Binary.decode

-- | Decode an unsigned 8-bit integer.
decode_u16 :: ByteString.Lazy.ByteString -> Int
decode_u16 = Convert.word16_to_int . decode_word16

-- | Little-endian variant of 'decode_u16'.
decode_u16_le :: ByteString.Lazy.ByteString -> Int
decode_u16_le = Convert.word16_to_int . decode_word16_le

-- | Decode a signed 16-bit integer.
decode_i16 :: ByteString.Lazy.ByteString -> Int
decode_i16 = Convert.int16_to_int . decode_int16

-- | Little-endian variant of 'decode_i16'.
decode_i16_le :: ByteString.Lazy.ByteString -> Int
decode_i16_le = decode_i16 . ByteString.Lazy.reverse

{- | Decode a signed 32-bit integer.

>>> decode_i32 (ByteString.Lazy.pack [0x00,0x00,0x03,0xe7]) == 0x03e7
True
-}
decode_i32 :: ByteString.Lazy.ByteString -> Int
decode_i32 = Convert.int32_to_int . Binary.decode

{- | Little-endian variant of 'decode_i32'.

>>> decode_i32_le (ByteString.Lazy.pack [0xe7,0x03,0x00,0x00]) == 0x03e7
True
-}
decode_i32_le :: ByteString.Lazy.ByteString -> Int
decode_i32_le = decode_i32 . ByteString.Lazy.reverse

{- | Decode an unsigned 32-bit integer.

>>> decode_u32 (ByteString.Lazy.pack [1,2,3,4]) == 0x01020304
True
-}
decode_u32 :: ByteString.Lazy.ByteString -> Int
decode_u32 = Convert.word32_to_int . decode_word32

{- | Little-endian variant of decode_u32.

>>> decode_u32_le (ByteString.Lazy.pack [1,2,3,4]) == 0x04030201
True
-}
decode_u32_le :: ByteString.Lazy.ByteString -> Int
decode_u32_le = Convert.word32_to_int . decode_word32_le

-- * Decode/Float

{- | Decode a 32-bit IEEE floating point number.

>>> decode_f32 (ByteString.Lazy.pack [64,73,6,37])
3.141
-}
decode_f32 :: ByteString.Lazy.ByteString -> Float
decode_f32 = Binary.Get.runGet Binary.Get.getFloatbe

-- | Little-endian variant of 'decode_f32'.
decode_f32_le :: ByteString.Lazy.ByteString -> Float
decode_f32_le = Binary.Get.runGet Binary.Get.getFloatle

-- | Decode a 64-bit IEEE floating point number.
decode_f64 :: ByteString.Lazy.ByteString -> Double
decode_f64 = Binary.Get.runGet Binary.Get.getDoublebe

-- * Decode/Ascii

-- | Decode an Ascii string, inverse of 'encode_ascii'.
decode_ascii :: ByteString.Lazy.ByteString -> ByteString.Char8.ByteString
{-# INLINE decode_ascii #-}
decode_ascii = ByteString.Char8.pack . ByteString.Lazy.Char8.unpack

-- * IO

-- | Read /n/ bytes from /h/ and run /f/.
read_decode :: (ByteString.Lazy.ByteString -> t) -> Int -> System.IO.Handle -> IO t
read_decode f n = fmap f . flip ByteString.Lazy.hGet n

-- | Type-specialised reader for 'Binary.decode'.
read_word32 :: System.IO.Handle -> IO Data.Word.Word32
read_word32 = read_decode Binary.decode 4

-- | 'read_decode' of 'decode_word32_le'.
read_word32_le :: System.IO.Handle -> IO Data.Word.Word32
read_word32_le = read_decode decode_word32_le 4

-- | 'ByteString.Lazy.hPut' of 'encode_word32'.
write_word32 :: System.IO.Handle -> Data.Word.Word32 -> IO ()
write_word32 h = ByteString.Lazy.hPut h . encode_word32

-- | 'ByteString.Lazy.hPut' of 'encode_word32_le'.
write_word32_le :: System.IO.Handle -> Data.Word.Word32 -> IO ()
write_word32_le h = ByteString.Lazy.hPut h . encode_word32_le

-- * Io/Int

-- | 'decode_i8' of 'ByteString.Lazy.hGet'.
read_i8 :: System.IO.Handle -> IO Int
read_i8 = read_decode decode_i8 1

-- | 'decode_i16' of 'ByteString.Lazy.hGet'.
read_i16 :: System.IO.Handle -> IO Int
read_i16 = read_decode decode_i16 2

-- | 'decode_i32' of 'ByteString.Lazy.hGet'.
read_i32 :: System.IO.Handle -> IO Int
read_i32 = read_decode decode_i32 4

-- | 'decode_i32_le' of 'ByteString.Lazy.hGet'.
read_i32_le :: System.IO.Handle -> IO Int
read_i32_le = read_decode decode_i32_le 4

-- | 'decode_u32' of 'ByteString.Lazy.hGet'.
read_u32 :: System.IO.Handle -> IO Int
read_u32 = read_decode decode_u32 4

-- | 'decode_u32_le' of 'ByteString.Lazy.hGet'.
read_u32_le :: System.IO.Handle -> IO Int
read_u32_le = read_decode decode_u32_le 4

-- | 'ByteString.Lazy.hPut' of 'encode_u32'.
write_u32 :: System.IO.Handle -> Int -> IO ()
write_u32 h = ByteString.Lazy.hPut h . encode_u32

-- | 'ByteString.Lazy.hPut' of 'encode_u32_le'.
write_u32_le :: System.IO.Handle -> Int -> IO ()
write_u32_le h = ByteString.Lazy.hPut h . encode_u32_le

-- * Io/Float

-- | 'decode_f32' of 'ByteString.Lazy.hGet'.
read_f32 :: System.IO.Handle -> IO Float
read_f32 = read_decode decode_f32 4

-- | 'decode_f32_le' of 'ByteString.Lazy.hGet'.
read_f32_le :: System.IO.Handle -> IO Float
read_f32_le = read_decode decode_f32_le 4

-- * Io/Ascii

-- | Read u8 length prefixed Ascii string (pascal string).
read_pstr :: System.IO.Handle -> IO ByteString.Char8.ByteString
read_pstr h = do
  n <- fmap decode_u8 (ByteString.Lazy.hGet h 1)
  fmap decode_ascii (ByteString.Lazy.hGet h n)

-- * Util

{- | Bundle header as a (strict) 'ByteString.Char8.ByteString'.

>>> ByteString.Char8.length bundleHeader_strict
8
-}
bundleHeader_strict :: ByteString.Char8.ByteString
bundleHeader_strict = ByteString.Char8.pack "#bundle\0"

{- | Bundle header as a lazy ByteString.

>>> ByteString.Lazy.length bundleHeader
8
-}
bundleHeader :: ByteString.Lazy.ByteString
{-# INLINE bundleHeader #-}
bundleHeader = ByteString.Lazy.Char8.fromChunks [bundleHeader_strict]

{- | The number of bytes required to align an Osc value to the next 4-byte boundary.

>>> map align [0::Int .. 7]
[0,3,2,1,0,3,2,1]

>>> map align [512::Int .. 519]
[0,3,2,1,0,3,2,1]
-}
align :: (Num i, Data.Bits.Bits i) => i -> i
{-# INLINE align #-}
align n = ((n + 3) Data.Bits..&. Data.Bits.complement 3) - n

-- * ByteString

-- | Is machine little endian?
isLittleEndian :: Bool
isLittleEndian = GHC.ByteOrder.targetByteOrder == GHC.ByteOrder.LittleEndian

-- | Byte-swap byte string in four-byte segments.
byteStringSwap32BitWords :: ByteString.ByteString -> ByteString.ByteString
byteStringSwap32BitWords xs =
  ByteString.Internal.unsafePackLenBytes
    (ByteString.length xs `quot` 4 * 4)
    [ ByteString.Unsafe.unsafeIndex xs $ i * 4 + j
    | i <- [0 .. ByteString.length xs `quot` 4 - 1]
    , j <- [3, 2, 1, 0]
    ]

-- | If target is little-endian, swap bytes to be in network order, else identity.
byteString32BitNetworkOrder :: ByteString.ByteString -> ByteString.ByteString
byteString32BitNetworkOrder x = if isLittleEndian then byteStringSwap32BitWords x else x
