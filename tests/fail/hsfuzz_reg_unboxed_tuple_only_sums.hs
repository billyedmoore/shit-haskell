{-# LANGUAGE UnboxedSums #-}
module Main where

mkPair :: Int -> (# Int, Int #)
mkPair x = (# x, x #)

main :: IO ()
main = case mkPair 1 of
  (# a, b #) -> print (a + b)
