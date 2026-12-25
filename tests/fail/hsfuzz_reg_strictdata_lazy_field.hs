module Main where

data LazyBox = LazyBox ~Int

main :: IO ()
main = print (case LazyBox 1 of LazyBox n -> n)
