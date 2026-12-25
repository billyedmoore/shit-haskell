{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

{-# NOINLINE intPrimOps #-}
intPrimOps :: Int -> Int -> (Int, Int, Int, Int, Int, Int, Int)
intPrimOps (I# a) (I# b) =
  ( I# (a +# b)
  , I# (a -# b)
  , I# (a *# b)
  , I# (a `quotInt#` b)
  , I# (a `remInt#` b)
  , I# (a `uncheckedIShiftL#` 3#)
  , I# (negateInt# a `uncheckedIShiftRA#` 2#)
  )

{-# NOINLINE wordPrimOps #-}
wordPrimOps :: Word -> Word -> (Word, Word, Word, Word, Word, Word, Word)
wordPrimOps (W# a) (W# b) =
  ( W# (a `plusWord#` b)
  , W# (a `minusWord#` b)
  , W# (a `timesWord#` b)
  , W# (a `and#` b)
  , W# (a `or#` b)
  , W# (a `xor#` b)
  , W# ((a `uncheckedShiftL#` 2#) `uncheckedShiftRL#` 1#)
  )

{-# NOINLINE floatDoublePrimOps #-}
floatDoublePrimOps :: Int -> Double -> Float -> (Double, Int, Float, Int)
floatDoublePrimOps (I# n) (D# d) (F# f) =
  case (d +## int2Double# n) *## 1.5## of
    d1 -> case (f `plusFloat#` 2.25#) `timesFloat#` 4.0# of
      f1 -> (D# d1, I# (double2Int# d1), F# f1, I# (float2Int# f1))

main :: IO ()
main = do
  print (intPrimOps 47 6)
  print (intPrimOps (-47) 6)
  print (wordPrimOps 0xF0A5 0x0FF3)
  print (floatDoublePrimOps 5 3.5 1.5)
