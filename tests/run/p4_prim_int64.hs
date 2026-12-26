{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

i64 :: Int# -> Int64#
i64 = intToInt64#

show64 :: Int64# -> Int
show64 x = I# (int64ToInt# x)

main :: IO ()
main = do
  let a = i64 100#
      b = i64 7#
      neg = negateInt64# a
  print (show64 neg, show64 (subInt64# a b), show64 (timesInt64# a b))
  print (show64 (quotInt64# a b), show64 (remInt64# a b))
  print (show64 (quotInt64# neg b), show64 (remInt64# neg b))
  print (I# (eqInt64# a a), I# (neInt64# a b))
  print (I# (ltInt64# b a), I# (leInt64# a a), I# (gtInt64# a b), I# (geInt64# b a))
  print (show64 (uncheckedIShiftL64# (i64 3#) 4#))
  print (show64 (uncheckedIShiftRA64# (i64 (-32#)) 2#))
  print (W# (int2Word# (int64ToInt# (uncheckedIShiftRL64# (i64 64#) 2#))))
