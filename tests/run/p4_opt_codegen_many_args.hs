{-# LANGUAGE MagicHash, BangPatterns #-}
module Main where

import GHC.Exts

{-# NOINLINE add10 #-}
add10 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
add10 a b c d e f g h i j =
  a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j

{-# NOINLINE mixedUnboxed9 #-}
mixedUnboxed9 :: Int# -> Double# -> Int# -> Double# -> Int -> Int# -> Double# -> Int# -> Int -> Double
mixedUnboxed9 a# b# c# d# e f# g# h# i =
  D# (int2Double# (a# +# c# +# f# +# h#) +## b# +## d# +## g#) + fromIntegral (e + i)

{-# NOINLINE tailMany #-}
tailMany :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
tailMany 0 !a !b !c !d !e !f !g = a + b + c + d + e + f + g
tailMany !n !a !b !c !d !e !f !g =
  tailMany (n - 1) (a + 1) (b + 2) (c + 3) (d + 4) (e + 5) (f + 6) (g + 7)

main :: IO ()
main = do
  let r1 = add10 1 2 3 4 5 6 7 8 9 10
      r2 = mixedUnboxed9 1# 1.5## 2# 2.5## 10 3# 3.0## 4# 20
      r3 = tailMany 100 0 0 0 0 0 0 0
  print (r1, r2, r3)
