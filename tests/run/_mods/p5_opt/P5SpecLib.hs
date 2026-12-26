{-# LANGUAGE BangPatterns #-}
module P5SpecLib
  ( polySumSq
  , polyDot
  , polyClamp
  ) where

{-# INLINABLE polySumSq #-}
{-# SPECIALIZE polySumSq :: [Int] -> Int #-}
{-# SPECIALIZE polySumSq :: [Double] -> Double #-}
polySumSq :: Num a => [a] -> a
polySumSq = go 0
  where
    go !acc []     = acc
    go !acc (x:xs) = go (acc + x * x) xs

{-# INLINABLE polyDot #-}
{-# SPECIALIZE INLINE polyDot :: [Int] -> [Int] -> Int #-}
{-# SPECIALIZE polyDot :: [Integer] -> [Integer] -> Integer #-}
polyDot :: Num a => [a] -> [a] -> a
polyDot xs ys = go 0 xs ys
  where
    go !acc (a:as) (b:bs) = go (acc + a * b) as bs
    go !acc _      _      = acc

{-# INLINABLE polyClamp #-}
{-# SPECIALIZE polyClamp :: Int -> Int -> Int -> Int #-}
polyClamp :: Ord a => a -> a -> a -> a
polyClamp lo hi x
  | x < lo    = lo
  | x > hi    = hi
  | otherwise = x
