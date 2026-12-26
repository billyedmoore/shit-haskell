{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import GHC.Exts
import GHC.Int
import GHC.Word
import Unsafe.Coerce (unsafeCoerce)

useVoid :: Void# -> Int# -> Int#
useVoid _ x = x +# 1#

main :: IO ()
main = do
  -- Sized Int8/16/32/64 <-> Int# and Word8/16/32/64 <-> Word#
  let i8a  = I# (int8ToInt# (intToInt8# 127#))
      i8b  = I# (int8ToInt# (intToInt8# 128#))
      i8c  = I# (int8ToInt# (intToInt8# (-1#)))
      i8d  = I# (int8ToInt# (word8ToInt8# (wordToWord8# 255##)))
      w8a  = W# (word8ToWord# (wordToWord8# 255##))
      w8b  = W# (word8ToWord# (wordToWord8# 256##))
      w8c  = W# (word8ToWord# (int8ToWord8# (intToInt8# (-1#))))
  print (i8a, i8b, i8c, i8d, w8a, w8b, w8c)

  let i16a = I# (int16ToInt# (intToInt16# 32767#))
      i16b = I# (int16ToInt# (intToInt16# 32768#))
      i16c = I# (int16ToInt# (word16ToInt16# (wordToWord16# 65535##)))
      w16a = W# (word16ToWord# (int16ToWord16# (intToInt16# (-2#))))
  print (i16a, i16b, i16c, w16a)

  let i32a = I# (int32ToInt# (intToInt32# 2147483647#))
      i32b = I# (int32ToInt# (intToInt32# 2147483648#))
      i32c = I# (int32ToInt# (word32ToInt32# (wordToWord32# 4294967295##)))
      w32a = W# (word32ToWord# (int32ToWord32# (intToInt32# (-3#))))
  print (i32a, i32b, i32c, w32a)

  let i64a = I# (int64ToInt# (intToInt64# (-9223372036854775807#)))
      w64a = W# (word64ToWord# (int64ToWord64# (intToInt64# (-1#))))
      i64b = I# (int64ToInt# (word64ToInt64# (wordToWord64# 18446744073709551615##)))
  print (i64a, w64a, i64b)

  -- IEEE bit casts
  let dw = W64# (castDoubleToWord64# (-2.5##))
      d' = D# (castWord64ToDouble# (case dw of W64# w -> w))
      fw = W32# (castFloatToWord32# 3.25#)
      f' = F# (castWord32ToFloat# (case fw of W32# w -> w))
  print (dw, d', fw, f')

  -- void# and unsafeCoerce#
  let vres = I# (useVoid void# 41#)
      uc1  = unsafeCoerce (Just (123 :: Int)) :: Maybe Word
      uc2  = I# (unsafeCoerce# (42## :: Word#))
  print (vres, uc1, uc2)
