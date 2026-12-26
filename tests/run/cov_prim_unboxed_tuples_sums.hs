{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums, BangPatterns #-}
module Main where

import GHC.Exts
import System.Mem (performGC)

-- Arity 0, 1, 2, 5, 7 unboxed tuples (mixed boxed + unboxed)
{-# NOINLINE mk0 #-}
mk0 :: Int -> (# #)
mk0 _ = (# #)

{-# NOINLINE mk1 #-}
mk1 :: Int -> (# Int# #)
mk1 (I# n) = (# n +# 1# #)

{-# NOINLINE mkMixed5 #-}
mkMixed5 :: Int -> Double -> String -> (# Int#, Double#, Word#, Char#, String #)
mkMixed5 (I# n) (D# d) s =
  (# n *# 3#, d *## 2.5##, int2Word# (n +# 10#), chr# (65# +# (n `remInt#` 26#)), s ++ "!" #)

-- Nested unboxed sums inside unboxed tuples and unboxed tuples inside unboxed sums
type USum3 = (# Int# | Double# | (# Int#, String #) #)

{-# NOINLINE mkSum3 #-}
mkSum3 :: Int -> USum3
mkSum3 n
  | m == 0 = (# case n of I# x -> x *# 10# | | #)
  | m == 1 = (# | case fromIntegral n * 0.5 of D# d -> d | #)
  | otherwise = (# | | (# case n of I# x -> x, "tag-" ++ show n #) #)
  where m = n `mod` 3

{-# NOINLINE showSum3 #-}
showSum3 :: USum3 -> String
showSum3 (# i | | #) = "I:" ++ show (I# i)
showSum3 (# | d | #) = "D:" ++ show (D# d)
showSum3 (# | | (# i, s #) #) = "P:" ++ show (I# i) ++ ":" ++ s

-- Returning unboxed tuple from a higher-order closure / PAP
{-# NOINLINE mkAdder #-}
mkAdder :: Int -> (Int -> (# Int#, Int# #))
mkAdder (I# k) = \(I# x) -> (# x +# k, x *# k #)

-- Recursive function passing unboxed tuple across calls + GC
{-# NOINLINE recUnboxed #-}
recUnboxed :: Int -> (# Int#, [Int] #) -> (# Int#, [Int] #)
recUnboxed 0 acc = acc
recUnboxed n (# s, xs #) =
  let !ns = s +# (case n of I# x -> x)
      !nxs = (n * 2) : xs
  in recUnboxed (n - 1) (# ns, nxs #)

main :: IO ()
main = do
  case mk0 1 of (# #) -> putStrLn "arity0-ok"
  case mk1 41 of (# x #) -> print (I# x)
  case mkMixed5 4 1.5 "hello" of
    (# i, d, w, c, s #) -> do
      performGC
      print (I# i, D# d, W# w, C# c, s)
  print [showSum3 (mkSum3 k) | k <- [0..8]]
  let f = mkAdder 7
  print [case f x of (# a, b #) -> (I# a, I# b) | x <- [1..5]]
  case recUnboxed 100 (# 0#, [] #) of
    (# s, xs #) -> do
      performGC
      print (I# s, length xs, sum xs)
