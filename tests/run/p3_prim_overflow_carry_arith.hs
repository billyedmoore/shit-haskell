{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Word

-- Covers overflow/carry/double-width integer & word primops, shifts,
-- bit reversals, byte swaps, and sized popCnt/clz/ctz.

main :: IO ()
main = do
  let !(I# maxI) = maxBound :: Int
      !(I# minI) = minBound :: Int
      !(W# maxW) = maxBound :: Word
  case addIntC# maxI 1# of (# r, c #) -> print (I# r, I# c)
  case addIntC# 10# 20# of (# r, c #) -> print (I# r, I# c)
  case subIntC# minI 1# of (# r, c #) -> print (I# r, I# c)
  case subIntC# 50# 8#  of (# r, c #) -> print (I# r, I# c)
  print (I# (mulIntMayOflo# 1000# 2000#) == 0)
  print (I# (mulIntMayOflo# maxI 2#) /= 0)
  case plusWord2# maxW 5## of (# hi, lo #) -> print (W# hi, W# lo)
  case timesWord2# maxW 3## of (# hi, lo #) -> print (W# hi, W# lo)
  case subWordC# 3## 5## of (# d, b #) -> print (W# d, I# b)
  case subWordC# 9## 4## of (# d, b #) -> print (W# d, I# b)
  case quotRemInt# (-17#) 5# of (# q, r #) -> print (I# q, I# r)
  case quotRemWord# 100## 7## of (# q, r #) -> print (W# q, W# r)
  case quotRemWord2# 1## 0## 3## of (# q, r #) -> print (W# q, W# r)
  print (I# (uncheckedIShiftL# 1# 10#), I# (uncheckedIShiftRA# (-16#) 2#), I# (uncheckedIShiftRL# 64# 3#))
  print (W# (byteSwap16# 0x1234##), W# (byteSwap32# 0x12345678##), W# (byteSwap# 0x0102030405060708##))
  print (W# (narrow8Word# (bitReverse8# 0xB4##)), W# (narrow16Word# (bitReverse16# 0x1234##)), W# (narrow32Word# (bitReverse32# 0x80000001##)))
  print (W# (popCnt8# 0xAA##), W# (popCnt16# 0xF0F0##), W# (popCnt32# 0x12345678##), W# (popCnt# 0xFF00FF00FF00FF00##))
  print (W# (clz8# 0x08##), W# (clz16# 0x0080##), W# (clz32# 0x00010000##), W# (clz# 1##))
  print (W# (ctz8# 0x10##), W# (ctz16# 0x0400##), W# (ctz32# 0x00080000##), W# (ctz# 0x100##))
