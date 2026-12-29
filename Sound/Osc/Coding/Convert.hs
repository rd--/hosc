-- | Type conversion.
module Sound.Osc.Coding.Convert where

import qualified Data.Int {- base -}
import qualified Data.Word {- base -}

-- * Int -> N

-- | Type specialised 'fromIntegral'
int_to_word8 :: Int -> Data.Word.Word8
int_to_word8 = fromIntegral

-- | Type specialised 'fromIntegral'
int_to_word32 :: Int -> Data.Word.Word32
int_to_word32 = fromIntegral

-- | Type specialised 'fromIntegral'.
int_to_word16 :: Int -> Data.Word.Word16
int_to_word16 = fromIntegral

-- | Type specialised 'fromIntegral'
int_to_int8 :: Int ->  Data.Int.Int8
int_to_int8 = fromIntegral

-- | Type specialised 'fromIntegral'
int_to_int16 :: Int ->  Data.Int.Int16
int_to_int16 = fromIntegral

-- | Type specialised 'fromIntegral'
int_to_int32 :: Int ->  Data.Int.Int32
int_to_int32 = fromIntegral

-- | Type specialised 'fromIntegral'
int_to_int64 :: Int ->  Data.Int.Int64
int_to_int64 = fromIntegral

-- * N -> Int

-- | Type specialised 'fromIntegral'
int8_to_int ::  Data.Int.Int8 -> Int
int8_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
int16_to_int ::  Data.Int.Int16 -> Int
int16_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
int32_to_int ::  Data.Int.Int32 -> Int
int32_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
int64_to_int ::  Data.Int.Int64 -> Int
int64_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
word8_to_int :: Data.Word.Word8 -> Int
word8_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
word16_to_int :: Data.Word.Word16 -> Int
word16_to_int = fromIntegral

-- | Type specialised 'fromIntegral'
word32_to_int :: Data.Word.Word32 -> Int
word32_to_int = fromIntegral

-- * N -> N

-- | Type specialised 'fromIntegral'
word16_to_word32 :: Data.Word.Word16 -> Data.Word.Word32
word16_to_word32 = fromIntegral

-- | Type specialised 'fromIntegral'
word32_to_word16 :: Data.Word.Word32 -> Data.Word.Word16
word32_to_word16 = fromIntegral

-- | Type specialised 'fromIntegral'
word32_to_int32 :: Data.Word.Word32 ->  Data.Int.Int32
word32_to_int32 = fromIntegral

-- | Type specialised 'fromIntegral'
word32_to_int64 :: Data.Word.Word32 ->  Data.Int.Int64
word32_to_int64 = fromIntegral

-- | Type specialised 'fromIntegral'
word64_to_int64 :: Data.Word.Word64 ->  Data.Int.Int64
word64_to_int64 = fromIntegral

-- | Type specialised 'fromIntegral'
int64_to_int32 ::  Data.Int.Int64 ->  Data.Int.Int32
int64_to_int32 = fromIntegral

-- | Type specialised 'fromIntegral'
int64_to_word32 ::  Data.Int.Int64 -> Data.Word.Word32
int64_to_word32 = fromIntegral

-- * N -> Real

-- | Type specialised 'fromIntegral'
word64_to_double :: Data.Word.Word64 -> Double
word64_to_double = fromIntegral

-- * Enum

-- | Type-specialised 'toEnum' of 'fromIntegral'
word8_to_enum :: Enum e => Data.Word.Word8 -> e
word8_to_enum = toEnum . fromIntegral

-- | Type-specialised 'toEnum' of 'fromIntegral'
word16_to_enum :: Enum e => Data.Word.Word16 -> e
word16_to_enum = toEnum . fromIntegral

-- | Type-specialised 'fromIntegral' of 'fromEnum'.
enum_to_word8 :: Enum e => e -> Data.Word.Word8
enum_to_word8 = fromIntegral . fromEnum

-- | Type-specialised 'fromIntegral' of 'fromEnum'.
enum_to_word16 :: Enum e => e -> Data.Word.Word16
enum_to_word16 = fromIntegral . fromEnum

-- * Enum/Char

-- | Type-specialised 'word8_to_enum'.
word8_to_char :: Data.Word.Word8 -> Char
word8_to_char = word8_to_enum

-- | Type-specialised 'enum_to_word8'.
char_to_word8 :: Char -> Data.Word.Word8
char_to_word8 = enum_to_word8
