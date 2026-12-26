module Main where

data Tri = A | B | C

redundant :: Tri -> Int
redundant _ = 0
redundant C = 3

main :: IO ()
main = print (redundant A)
