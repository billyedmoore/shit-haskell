{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

{-# NOINLINE evalBranch #-}
evalBranch :: Int# -> Int# -> Double# -> Float# -> String -> (Int, Double, Float, String)
evalBranch a b d f tag =
  let q = quotInt# a b
      r = remInt# a b
      w = plusWord# (int2Word# q) (int2Word# r)
      d' = if isTrue# (d >=## 2.5##) then d *## 2.0## else d +## 1.5##
      f' = if isTrue# (f `ltFloat#` 3.0#) then f `plusFloat#` 2.0# else f `minusFloat#` 1.0#
      i' = if isTrue# (q ==# r)
           then word2Int# w +# 100#
           else if isTrue# (a <# b)
                then negateInt# a
                else q *# 10# +# r
  in (I# i', D# d', F# f', tag ++ ":" ++ show (W# w))

main :: IO ()
main = do
  print (evalBranch 17# 5# 3.0## 1.5# "a")
  print (evalBranch 12# 5# 1.0## 4.5# "b")
  print (evalBranch 3#  7# 2.5## 3.0# "c")
  print (evalBranch (-17#) 5# 0.5## 0.5# "d")
