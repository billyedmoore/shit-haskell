{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.List (foldl')

-- Strict accumulator + worker/wrapper + unboxed loop under -O2
collatzSteps :: Int -> Int
collatzSteps = go 0
  where
    go !acc 1 = acc
    go !acc n
      | even n    = go (acc + 1) (n `div` 2)
      | otherwise = go (acc + 1) (3 * n + 1)

-- Product returning worker-wrapper candidate
stats :: [Int] -> (Int, Int, Int)
stats = foldl' step (0, maxBound, minBound)
  where
    step (!s, !mn, !mx) !x = (s + x, min mn x, max mx x)

-- Must NOT float bottom out of a branch that isn't taken!
guardedBottom :: Bool -> Int -> Int
guardedBottom flag x =
  let bad = error "must-not-force" :: Int
  in if flag then x + 1 else bad

-- Polymorphic function specialized at Int and Double
{-# SPECIALIZE polySum :: [Int] -> Int #-}
{-# SPECIALIZE polySum :: [Double] -> Double #-}
polySum :: Num a => [a] -> a
polySum = foldl' (\ !acc x -> acc + x * x) 0

main :: IO ()
main = do
  print (map collatzSteps [1..25])
  print (stats [3, -7, 42, 0, 19, -2, 88])
  print (guardedBottom True 10)
  r <- try (evaluate (guardedBottom False 10)) :: IO (Either ErrorCall Int)
  print (either (const "caught") show r)
  print (polySum [1..100 :: Int], polySum [0.5, 1.5, 2.5, 3.5 :: Double])
