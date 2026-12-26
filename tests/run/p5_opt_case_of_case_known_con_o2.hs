{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
module Main where

import GHC.Exts

data Tag = TA Int | TB Int Int | TC Double | TD String

{-# INLINE classify #-}
classify :: Int -> Tag
classify n
  | n < 0     = TA (negate n)
  | n == 0    = TC 1.5
  | even n    = TB n (n `div` 2)
  | otherwise = TD ("odd:" ++ show n)

{-# NOINLINE score #-}
score :: Int -> (# Int#, Double# #)
score n = case classify n of
  TA k   -> (# case k * 2 of I# i -> i, 0.5## #)
  TB a b -> (# case a + b of I# i -> i, 1.25## #)
  TC d   -> (# 0#, case d of D# x -> x #)
  TD s   -> (# case length s of I# i -> i, 2.5## #)

{-# INLINE toSum #-}
toSum :: Int -> (# Int# | Double# | String #)
toSum n
  | n `mod` 3 == 0 = (# case n * 10 of I# i -> i | | #)
  | n `mod` 3 == 1 = (# | case fromIntegral n * 0.5 of D# d -> d | #)
  | otherwise      = (# | | "s" ++ show n #)

{-# NOINLINE evalSum #-}
evalSum :: Int -> String
evalSum n = case toSum n of
  (# i | | #) -> "I:" ++ show (I# i)
  (# | d | #) -> "D:" ++ show (D# d)
  (# | | s #) -> "S:" ++ s

main :: IO ()
main = do
  let res = [ case score k of (# i, d #) -> (I# i, D# d) | k <- [-3..4] ]
  print res
  print (map evalSum [0..8])
