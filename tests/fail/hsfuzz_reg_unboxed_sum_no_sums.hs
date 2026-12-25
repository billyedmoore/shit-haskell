{-# LANGUAGE UnboxedTuples, NoUnboxedSums #-}
module Main where

mkSum :: Int -> (# Int | Bool #)
mkSum x = (# x | #)

main :: IO ()
main = case mkSum 1 of
  (# n | #) -> print n
  (# | b #) -> print b
