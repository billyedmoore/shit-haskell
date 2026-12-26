{-# LANGUAGE BangPatterns #-}
module Main where

import Data.List (foldl', unfoldr)

-- Stream/list fusion pipelines under -O2
pipeline :: Int -> Int
pipeline n =
  foldl' (+) 0
    . map (\x -> x * 3 + 1)
    . filter (\x -> x `mod` 5 /= 0)
    $ [1..n]

-- Unfoldr + take + zipWith
fibsUnfold :: [Int]
fibsUnfold = unfoldr (\(a, b) -> Just (a, (b, a + b))) (0, 1)

-- Non-trivial join point with multiple return continuations
classifyTree :: Int -> Int
classifyTree n = go n 0
  where
    go 0 !acc = acc
    go k !acc =
      let delta = case k `mod` 4 of
            0 -> k * 2
            1 -> k + 7
            2 -> negate k
            _ -> k `div` 2
      in go (k - 1) (acc + delta)

main :: IO ()
main = do
  print (pipeline 200, pipeline 1000)
  print (take 20 fibsUnfold)
  print (map classifyTree [0, 1, 5, 20, 100, 500])
