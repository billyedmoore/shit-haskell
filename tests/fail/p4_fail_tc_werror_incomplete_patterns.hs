module Main where

data Tri = A | B | C

partial :: Tri -> Int
partial A = 1
partial B = 2

main :: IO ()
main = print (partial A)
