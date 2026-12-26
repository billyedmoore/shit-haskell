{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

w64 :: Word# -> Word64#
w64 = wordToWord64#

showW64 :: Word64# -> Word
showW64 x = W# (word64ToWord# x)

main :: IO ()
main = do
  let a = w64 100##
      b = w64 7##
  print (showW64 (plusWord64# a b), showW64 (subWord64# a b))
  print (showW64 (quotWord64# a b), showW64 (remWord64# a b))
  print (I# (eqWord64# a a), I# (neWord64# a b))
  print (I# (ltWord64# b a), I# (leWord64# a a), I# (gtWord64# a b), I# (geWord64# b a))
  let m1 = w64 0x0f0f0f0f##
      m2 = w64 0x00ff00ff##
  print (showW64 (and64# m1 m2), showW64 (or64# m1 m2), showW64 (xor64# m1 m2))
  print (showW64 (and64# (not64# m1) (w64 0xff##)))
  print (showW64 (uncheckedShiftL64# (w64 3##) 5#))
  let x = w64 0x0001020304050607##
  print (W# (clz64# x), W# (ctz64# x), W# (popCnt64# x))
  print (showW64 (byteSwap64# (byteSwap64# x)))
  print (showW64 (bitReverse64# (bitReverse64# x)))
