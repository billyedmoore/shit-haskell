{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums, BangPatterns #-}
module Main where

import GHC.Exts

type Step = (# Int# | (# Int#, Double# #) #)

{-# NOINLINE stepFn #-}
stepFn :: Int# -> Double# -> Step
stepFn n d =
  case n `remInt#` 3# of
    0# -> (# n *# 2# | #)
    _  -> (# | (# n +# 1#, d +## 0.5## #) #)

loop :: Int# -> Int# -> Double# -> (# Int#, Double# #)
loop 0# accI accD = (# accI, accD #)
loop k accI accD =
  case stepFn k accD of
    (# x | #) -> loop (k -# 1#) (accI +# x) accD
    (# | (# x, y #) #) -> loop (k -# 1#) (accI +# x) y

main :: IO ()
main = do
  case loop 500# 0# 0.0## of
    (# i, d #) -> print (I# i, D# d)
