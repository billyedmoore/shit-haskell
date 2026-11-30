module Main where

import CallbackForward (forward)

{-# NOINLINE walk #-}
walk :: (Int -> Int) -> Int -> Int -> Int
walk callback n x
  | n <= 0 = x
  | otherwise = 1 + callback (walk callback (n - 1) x)

main :: IO ()
main = do
  print (forward walk (+ 1) 3 10)
  print (forward walk (const 7) 1 undefined)
