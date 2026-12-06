module Main where

class Box item where
  empty :: item
  measure :: item -> Int

instance Box Int where
  empty = 0
  measure = id

instance Box Bool where
  empty = False
  measure _ = 1

bad :: Int
bad = measure empty

main :: IO ()
main = print bad
