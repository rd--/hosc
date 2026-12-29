{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}

{- | Byte-level coding utility functions.
  This form does not require the binary library.
-}
module Sound.Osc.Coding.Byte.Plain where

import qualified Control.Exception {- base -}
import qualified Control.Monad.ST {- base -}
import qualified Data.Bits {- base -}
import qualified Data.Char {- base -}
import qualified Data.Int {- base -}
import qualified Data.Word {- base -}
import qualified System.IO {- base -}

import qualified Data.Array.ST {- array -}
import qualified Data.Array.Unsafe {- array -}

-- * Util

singletonArray :: (Data.Array.ST.MArray a e m) => e -> m (a Int e)
singletonArray = Data.Array.ST.newArray (0, 0 :: Int)

fromArray :: (Data.Array.ST.MArray a e m) => a Int e -> m e
fromArray = flip Data.Array.ST.readArray 0

type Cast s t = Control.Monad.ST.ST s t

type Array s t = Data.Array.ST.MArray (Data.Array.ST.STUArray s) t (Control.Monad.ST.ST s)

castInt :: (Array s a, Array s b) => a -> Control.Monad.ST.ST s b
castInt d =
  fromArray =<< Data.Array.Unsafe.castSTUArray =<< singletonArray d

-- * Bytes

-- | List of Word8
type ByteArray = [Data.Word.Word8]

-- | Fetch byte n of the value a (zero indexed).
byte :: (Integral a, Data.Bits.Bits a) => Int -> a -> Data.Word.Word8
byte n i = fromIntegral ((Data.Bits.shiftR i (n * 8)) Data.Bits..&. 0xFF)

i8_bytes :: Int -> ByteArray
i8_bytes n = [fromIntegral n]

i16_bytes :: Int -> ByteArray
i16_bytes n = [byte 1 n, byte 0 n]

i32_bytes :: Int -> ByteArray
i32_bytes n = [byte 3 n, byte 2 n, byte 1 n, byte 0 n]

u32_bytes :: Int -> ByteArray
u32_bytes = i32_bytes

i64_bytes :: Integer -> ByteArray
i64_bytes n = [byte 7 n, byte 6 n, byte 5 n, byte 4 n, byte 3 n, byte 2 n, byte 1 n, byte 0 n]

u64_bytes :: Integer -> ByteArray
u64_bytes = i64_bytes

-- * Cast

cast_f32_i32 :: Float -> Data.Int.Int32
cast_f32_i32 d = Control.Monad.ST.runST (castInt d :: Cast s Data.Int.Int32)

{- | Float to Word32

>>> cast_f32_u32 3.141
1078527525
-}
cast_f32_u32 :: Float -> Data.Word.Word32
cast_f32_u32 d = Control.Monad.ST.runST (castInt d :: Cast s Data.Word.Word32)

{- | Float to ByteArray, Network Order (Big Endian)

>>> f32_bytes 1.0
[63,128,0,0]

>>> f32_bytes pi
[64,73,15,219]
-}
f32_bytes :: Float -> ByteArray
f32_bytes f = i32_bytes (fromIntegral (cast_f32_i32 f))

f64_f32 :: Double -> Float
f64_f32 n = realToFrac n

f32_f64 :: Float -> Double
f32_f64 n = realToFrac n

cast_f64_i64 :: Double -> Data.Int.Int64
cast_f64_i64 d = Control.Monad.ST.runST (castInt d :: Cast s Data.Int.Int64)

{- | Double to Word64

>>> cast_f64_u64 3.141
4614255322014802772
-}
cast_f64_u64 :: Double -> Data.Word.Word64
cast_f64_u64 d = Control.Monad.ST.runST (castInt d :: Cast s Data.Word.Word64)

{- | Double to ByteArray, Network Order (Big Endian)

>>> f64_bytes 1.0
[63,240,0,0,0,0,0,0]

>>> f64_bytes pi
[64,9,33,251,84,68,45,24]
-}
f64_bytes :: Double -> ByteArray
f64_bytes f = i64_bytes (fromIntegral (cast_f64_i64 f))

str_bytes :: String -> ByteArray
str_bytes s = map (fromIntegral . Data.Char.ord) s

-- | pstr = pascal string
pstr_bytes :: String -> ByteArray
pstr_bytes s = i8_bytes n ++ str_bytes s
 where
  n = length s

bytes_str :: ByteArray -> String
bytes_str s = map (Data.Char.chr . fromIntegral) s

shift_byte_left :: (Data.Bits.Bits b, Num b) => Data.Word.Word8 -> Int -> b
shift_byte_left n i = Data.Bits.shiftL (fromIntegral n) i

bytes_i8 :: ByteArray -> Int
bytes_i8 [a] = shift_byte_left a 0
bytes_i8 _ = error "illegal input"

bytes_i16 :: ByteArray -> Int
bytes_i16 [b, a] = shift_byte_left b 8 + shift_byte_left a 0
bytes_i16 _ = error "illegal input"

bytes_i32 :: ByteArray -> Int
bytes_i32 [d, c, b, a] = shift_byte_left d 24 + shift_byte_left c 16 + shift_byte_left b 8 + shift_byte_left a 0
bytes_i32 _ = error "illegal input"

bytes_i64 :: ByteArray -> Integer
bytes_i64 [h, g, f, e, d, c, b, a] =
  shift_byte_left h 56
    + shift_byte_left g 48
    + shift_byte_left f 40
    + shift_byte_left e 32
    + shift_byte_left d 24
    + shift_byte_left c 16
    + shift_byte_left b 8
    + shift_byte_left a 0
bytes_i64 _ = error "illegal input"

cast_i32_f32 :: Data.Int.Int32 -> Float
cast_i32_f32 d = Control.Monad.ST.runST (castInt d :: Cast s Float)

{- | Word32 to Float

>>> cast_u32_f32 1078527525
3.141
-}
cast_u32_f32 :: Data.Word.Word32 -> Float
cast_u32_f32 d = Control.Monad.ST.runST (castInt d :: Cast s Float)

bytes_f32 :: ByteArray -> Float
bytes_f32 b = cast_i32_f32 (fromIntegral (bytes_i32 b))

cast_i64_f64 :: Data.Int.Int64 -> Double
cast_i64_f64 d = Control.Monad.ST.runST (castInt d :: Cast s Double)

bytes_f64 :: ByteArray -> Double
bytes_f64 b = cast_i64_f64 (fromIntegral $ bytes_i64 b)

-- * Io

bytesWrite :: FilePath -> ByteArray -> IO ()
bytesWrite fn u =
  Control.Exception.bracket
    (System.IO.openFile fn System.IO.WriteMode)
    System.IO.hClose
    (flip System.IO.hPutStr (bytes_str u))
