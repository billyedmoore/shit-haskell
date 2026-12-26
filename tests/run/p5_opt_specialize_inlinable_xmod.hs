module Main where

import P5SpecLib

main :: IO ()
main = do
  print (polySumSq ([1..10] :: [Int]))
  print (polySumSq ([1.5, 2.5, 3.5] :: [Double]))
  print (polySumSq ([1000000000000, 2000000000000] :: [Integer]))
  print (polyDot ([1, 2, 3, 4] :: [Int]) [5, 6, 7, 8])
  print (polyDot ([10^15, 2] :: [Integer]) [3, 10^15])
  print (polyClamp (10 :: Int) 20 5, polyClamp (10 :: Int) 20 15, polyClamp (10 :: Int) 20 25)
  print (polyClamp (0.0 :: Double) 1.0 1.5)
