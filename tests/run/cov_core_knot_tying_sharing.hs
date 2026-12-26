module Main where

import Data.Array (Array, array, (!))

-- Single-pass repmin via tying-the-knot
data Tree = Leaf Int | Fork Tree Tree deriving Show

repmin :: Tree -> Tree
repmin t = t'
  where
    (t', m) = go t m
    go (Leaf x) g = (Leaf g, x)
    go (Fork l r) g =
      let (l', ml) = go l g
          (r', mr) = go r g
      in (Fork l' r', min ml mr)

-- Infinite lazy streams (Fibonacci + Hamming numbers)
fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

hamming :: [Integer]
hamming = 1 : merge (map (* 2) hamming) (merge (map (* 3) hamming) (map (* 5) hamming))
  where
    merge xs@(x:xs') ys@(y:ys')
      | x < y     = x : merge xs' ys
      | x > y     = y : merge xs ys'
      | otherwise = x : merge xs' ys'
    merge xs [] = xs
    merge [] ys = ys

-- Memoized DP via lazy array (if sharing breaks, fibArr 60 would hang!)
fibArr :: Int -> Integer
fibArr n = a ! n
  where
    a :: Array Int Integer
    a = array (0, n) [(i, go i) | i <- [0..n]]
    go 0 = 0
    go 1 = 1
    go k = a ! (k - 1) + a ! (k - 2)

main :: IO ()
main = do
  let t = Fork (Fork (Leaf 9) (Leaf 3)) (Fork (Leaf 7) (Leaf 5))
  print (repmin t)
  print (take 15 fibs)
  print (take 20 hamming)
  print (fibArr 50, fibArr 70)
