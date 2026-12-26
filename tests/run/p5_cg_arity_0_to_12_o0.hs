{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

{-# NOINLINE f0 #-}
f0 :: Int
f0 = 1

{-# NOINLINE f1 #-}
f1 :: Int# -> Int
f1 a = I# a + 10

{-# NOINLINE f2 #-}
f2 :: Int# -> Double# -> Double
f2 a b = fromIntegral (I# a) + D# b

{-# NOINLINE f3 #-}
f3 :: Int -> Word# -> Float# -> Double
f3 a b c = fromIntegral a + fromIntegral (W# b) + realToFrac (F# c)

{-# NOINLINE f5 #-}
f5 :: Int# -> Word# -> Double# -> Float# -> Int -> Double
f5 a b c d e = fromIntegral (I# a) + fromIntegral (W# b) + D# c + realToFrac (F# d) + fromIntegral e

{-# NOINLINE f8 #-}
f8 :: Int -> Int# -> Word# -> Double# -> Float# -> String -> Int# -> Double# -> (Int, Double, Int)
f8 a1 a2 a3 a4 a5 a6 a7 a8 =
  ( a1 + I# a2 + fromIntegral (W# a3) + I# a7
  , D# a4 + realToFrac (F# a5) + D# a8
  , length a6
  )

{-# NOINLINE f12 #-}
f12 :: Int -> Int# -> Word# -> Double# -> Float# -> Int
    -> Int# -> Word# -> Double# -> Float# -> String -> Int -> (Int, Double, String)
f12 b1 i1 w1 d1 fl1 b2 i2 w2 d2 fl2 s b3 =
  ( b1 + I# i1 + fromIntegral (W# w1) + b2 + I# i2 + fromIntegral (W# w2) + b3
  , D# d1 + realToFrac (F# fl1) + D# d2 + realToFrac (F# fl2)
  , s ++ ":" ++ show (b1 + b3)
  )

main :: IO ()
main = do
  print f0
  print (f1 5#)
  print (f2 3# 2.5##)
  print (f3 4 6## 1.5#)
  print (f5 1# 2## 3.5## 4.25# 5)
  print (f8 10 20# 30## 1.5## 2.5# "hello" 40# 3.0##)
  print (f12 1 2# 3## 4.5## 5.25# 6 7# 8## 9.5## 10.25# "arity12" 12)
