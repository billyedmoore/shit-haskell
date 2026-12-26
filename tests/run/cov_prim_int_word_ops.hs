{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts

main :: IO ()
main = do
  -- Int# arithmetic + overflow-detecting primops
  let a = 100#; b = 7#; neg = -100#
  print (I# (a +# b), I# (a -# b), I# (a *# b), I# (negateInt# a))
  case quotRemInt# a b of (# q, r #) -> print (I# q, I# r)
  case quotRemInt# neg b of (# q, r #) -> print (I# q, I# r)
  case quotRemInt# a (-7#) of (# q, r #) -> print (I# q, I# r)
  case quotRemInt# neg (-7#) of (# q, r #) -> print (I# q, I# r)
  case addIntC# (case maxBound :: Int of I# m -> m) 1# of
    (# res, c #) -> print (I# res == minBound, I# c /= 0)
  case subIntC# (case minBound :: Int of I# m -> m) 1# of
    (# res, c #) -> print (I# res == maxBound, I# c /= 0)
  case timesInt2# 1000000000# 1000000000# of
    (# isH, hi, lo #) -> print (I# isH, I# hi, I# lo)
  -- Word# arithmetic + bitwise + bit-counting primops
  let w1 = 0xF0F0F0F0##
      w2 = 0x0FF00FF0##
  print (W# (and# w1 w2), W# (or# w1 w2), W# (xor# w1 w2))
  print (W# (uncheckedShiftL# 1## 12#), W# (uncheckedShiftRL# 0x8000## 4#))
  print (I# (uncheckedIShiftL# 1# 10#), I# (uncheckedIShiftRA# (-16#) 2#), I# (uncheckedIShiftRL# (-1#) 60#))
  print (W# (popCnt# 0xF0F0##), W# (ctz# 0x1800##), W# (clz# 0x00FF##))
  print (W# (byteSwap# 0x0102030405060708##))
  case plusWord2# (case maxBound :: Word of W# m -> m) 5## of
    (# hi, lo #) -> print (W# hi, W# lo)
  case timesWord2# 0x100000000## 0x100000000## of
    (# hi, lo #) -> print (W# hi, W# lo)
  case quotRemWord# 100## 7## of
    (# q, r #) -> print (W# q, W# r)
  -- Comparisons
  print (I# (3# ==# 3#), I# (3# /=# 4#), I# ((-1#) <# 0#), I# (gtWord# (not# 0##) 1##))
