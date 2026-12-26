{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Int
import GHC.Word

-- Covers sized Int8#/Int16#/Int32#/Word8#/Word16#/Word32# primops,
-- Float#/Double# bit casts, decodeFloat/decodeDouble, and IEEE edge cases.

main :: IO ()
main = do
  let i8  = plusInt8# (intToInt8# 100#) (intToInt8# 50#)
      i16 = subInt16# (intToInt16# (-30000#)) (intToInt16# 5000#)
      i32 = timesInt32# (intToInt32# 50000#) (intToInt32# 1000#)
      w8  = plusWord8# (wordToWord8# 200##) (wordToWord8# 100##)
      w16 = subWord16# (wordToWord16# 10##) (wordToWord16# 20##)
      w32 = timesWord32# (wordToWord32# 100000##) (wordToWord32# 100000##)
  print (I# (int8ToInt# i8), I# (int16ToInt# i16), I# (int32ToInt# i32))
  print (W# (word8ToWord# w8), W# (word16ToWord# w16), W# (word32ToWord# w32))
  print (I# (int8ToInt# (quotInt8# (intToInt8# (-25#)) (intToInt8# 4#))),
         I# (int8ToInt# (remInt8#  (intToInt8# (-25#)) (intToInt8# 4#))))
  print (I# (gtInt16# (intToInt16# 5#) (intToInt16# (-5#))),
         I# (ltWord32# (wordToWord32# 3##) (wordToWord32# 7##)))
  let f1 = 1.5#
      d1 = -2.25##
      fw = castFloatToWord32# f1
      dw = castDoubleToWord64# d1
  print (W32# fw, F# (castWord32ToFloat# fw))
  print (W64# dw, D# (castWord64ToDouble# dw))
  case decodeFloat_Int# f1 of (# m, e #) -> print (I# m, I# e)
  case decodeDouble_Int64# d1 of (# m, e #) -> print (I64# m, I# e)
  print (F# (sqrtFloat# 9.0#), D# (sqrtDouble# 16.0##))
  let nanD = 0.0## /## 0.0##
      infD = 1.0## /## 0.0##
      neg0 = negateDouble# 0.0##
  print (I# (nanD ==## nanD), I# (nanD /=## nanD), I# (infD >## 1.0e300##), I# (neg0 ==## 0.0##))
  print (W64# (castDoubleToWord64# neg0))
