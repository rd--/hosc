-- | Bit-level type casts and byte layout string typecasts.
module Sound.Osc.Coding.Cast where

import qualified Data.Char {- base -}
import qualified Data.Word {- base -}

import qualified Sound.Osc.Coding.Byte as Byte {- hosc3 -}
import qualified Sound.Osc.Coding.Convert as Convert {- hosc -}

{- | The IEEE byte representation of a float.

>>> f32_w32 pi
1078530011

>>> f32_w32 (-7913907.5)
3404825447

>>> 23 ^ 7
3404825447
-}
f32_w32 :: Float -> Data.Word.Word32
f32_w32 = Byte.decode_word32 . Byte.encode_f32

{- | Inverse of 'f32_w32'.

>>> w32_f32 1078530011
3.1415927

>>> w32_f32 (23 ^ 7)
-7913907.5
-}
w32_f32 :: Data.Word.Word32 -> Float
w32_f32 = Byte.decode_f32 . Byte.encode_word32

{- | The IEEE byte representation of a double.

>>> f64_w64 pi
4614256656552045848

>>> f64_w64 1.6822072834e-314
3404825447
-}
f64_w64 :: Double -> Data.Word.Word64
f64_w64 = Byte.decode_word64 . Byte.encode_f64

{- | Inverse of 'f64_w64'.

>>> w64_f64 4614256656552045848
3.141592653589793

>>> w64_f64 (23 ^ 7)
1.6822072834e-314
-}
w64_f64 :: Data.Word.Word64 -> Double
w64_f64 = Byte.decode_f64 . Byte.encode_word64

-- | Transform a haskell string into a C string (a null suffixed byte string).
str_cstr :: String -> [Data.Word.Word8]
str_cstr s = map (Convert.int_to_word8 . Data.Char.ord) s ++ [0]

-- | Inverse of 'str_cstr'.
cstr_str :: [Data.Word.Word8] -> String
cstr_str = map (Data.Char.chr . Convert.word8_to_int) . takeWhile (/= 0)

-- | Transform a haskell string to a pascal string (a length prefixed byte string).
str_pstr :: String -> [Data.Word.Word8]
str_pstr s = Convert.int_to_word8 (length s) : map (Convert.int_to_word8 . Data.Char.ord) s

-- | Inverse of 'str_pstr'.
pstr_str :: [Data.Word.Word8] -> String
pstr_str = map (Data.Char.chr . Convert.word8_to_int) . drop 1
