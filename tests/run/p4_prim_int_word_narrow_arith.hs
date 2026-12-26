{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts

main :: IO ()
main = do
  print (I# (3# <=# 3#), I# (4# <=# 3#), I# ((-5#) <=# 0#))
  print (I# (narrow8Int# 255#), I# (narrow8Int# 127#), I# (narrow8Int# 128#))
  print (I# (narrow16Int# 65535#), I# (narrow16Int# 32768#))
  print (I# (narrow32Int# 2147483647#), I# (narrow32Int# (-1#)))
  print (I# (eqWord# 5## 5##), I# (neWord# 5## 6##))
  print (I# (ltWord# 2## 5##), I# (leWord# 5## 5##), I# (geWord# 5## 4##))
  print (W# (quotWord# 100## 7##), W# (remWord# 100## 7##))
  let (# s1, c1 #) = addWordC# 10## 20##
      (# s2, c2 #) = addWordC# (not# 0##) 1##
  print (W# s1, I# c1, W# s2, I# c2)
  print (W# (bitReverse# (bitReverse# 0x12345678##)))
  let i8  = intToInt8# (-5#)
      w8  = int8ToWord8# i8
      i8' = word8ToInt8# w8
      i16  = intToInt16# (-1000#)
      w16  = int16ToWord16# i16
      i16' = word16ToInt16# w16
      i32  = intToInt32# (-100000#)
      w32  = int32ToWord32# i32
      i32' = word32ToInt32# w32
      i64  = intToInt64# (-9999999#)
      w64  = int64ToWord64# i64
      i64' = word64ToInt64# w64
  print (I# (int8ToInt# i8'), W# (word8ToWord# w8))
  print (I# (int16ToInt# i16'), W# (word16ToWord# w16))
  print (I# (int32ToInt# i32'), W# (word32ToWord# w32))
  print (I# (int64ToInt# i64'), W# (word64ToWord# w64))
