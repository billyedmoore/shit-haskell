module Main where

newtype N = N Int deriving Show
data Pair = Pair Int N deriving Show

build :: Int -> Pair
build 0 = Pair 1 (N 2)
build n = case build (n - 1) of
  Pair a (N b) -> Pair (a + b) (N (b + 1))

main :: IO ()
main = print [build i | i <- [0..15]]
